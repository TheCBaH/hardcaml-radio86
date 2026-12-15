(* The crossings of 2^31 and 2^32 and the other things that an int of 32 bits would break. *)

module Clock = Rk86_clock
module Sha256 = I8080_core.Sha256
module Frame = I8080_core.Frame
module Instr = I8080_core.Instr
module Pipeline = I8080_core.Pipeline
module Events = Rk86_stream.Events
module Analysis = Rk86_stream.Analysis
module Samples = Rk86_stream.Samples
module Observe = Rk86_stream.Observe
module Session = Rk86_session.Session
module Decode = Rk86_session.Decode
module Inject = Rk86_console_core.Inject
module Cells = Rk86_console_core.Cells
module Loop = Rk86_console_core.Loop.Make (Stub.Engine)

let clock s = Option.get (Clock.of_string s)
let show = Clock.to_string
let two31 = clock "2147483648"
let two32 = clock "4294967296"

let hex s =
  String.concat "" (List.init (String.length s) (fun i -> Printf.sprintf "%02x" (Char.code s.[i])))

let ok = function Ok x -> x | Error m -> failwith m

(* lengths on both sides of the padding's block boundary, and a feed in pieces *)
let sha256 () =
  List.iter
    (fun s -> Printf.printf "sha256 %d %s\n" (String.length s) (Sha256.hex s))
    [
      "";
      "abc";
      String.make 55 'a';
      String.make 56 'a';
      String.make 64 'a';
      String.init 1000 (fun i -> Char.chr (i land 0xff));
    ];
  let t = Sha256.init () in
  let bytes = Bytes.init 300 (fun i -> Char.chr (255 - (i land 0xff))) in
  List.iter (fun (off, len) -> Sha256.feed t bytes off len) [ (0, 1); (1, 62); (63, 2); (65, 235) ];
  Printf.printf "sha256 pieces %s\n" (Sha256.finish t)

let read h batch =
  let seen = ref [] in
  Samples.Reader.batch h batch ~f:(fun e -> seen := e :: !seen)
  |> Result.map (fun b -> (b, List.rev !seen))

let sha1 () =
  List.iter
    (fun s -> Printf.printf "sha1 %d %s\n" (String.length s) (Rk86_spec.Sha1.hex s))
    [
      "";
      "abc";
      String.make 55 'a';
      String.make 56 'a';
      String.make 64 'a';
      String.init 1024 (fun i -> Char.chr (255 - (i land 0xff)));
    ]

(* one batch with nothing in it from 0 to 2^32 *)
let empty_batch () =
  let h = Samples.header ~tier:Console ~watch:[] in
  let w = Samples.Writer.create h in
  let batch = Samples.Writer.finish w ~end_:two32 in
  let b, seen = ok (read h batch) in
  Printf.printf "empty batch %s: %s-%s, %d entries, next %b\n" (hex batch) (show b.start)
    (show b.end_) (List.length seen)
    (b.next = String.length batch)

(* a slice of 1,000 clocks with the stop more than 2^31 clocks away *)
let far_stop () =
  let l = Loop.create ~slice:1000 ~adaptive:false ~now_ms:(fun () -> 0.) () in
  let b = Loop.round ~stop_at:two32 l in
  Printf.printf "far stop: ran %d, at %s\n" b.clocks (show (Loop.cycle l));
  Loop.close l

let action_free () =
  let l = Loop.create ~adaptive:false ~now_ms:(fun () -> 0.) () in
  ignore (Loop.round l);
  let text = Session.print (Loop.session l) in
  Loop.close l;
  (* the same session, stopped past 2^32 *)
  let header = List.filteri (fun i _ -> i < 4) (String.split_on_char '\n' text) in
  List.iter
    (fun text ->
      let s = ok (Session.parse text) in
      Printf.printf "action-free: %s, reprinted %b\n"
        (String.concat "; " (List.map (fun (l : Session.line) -> show l.cycle) s.lines))
        (Session.print s = text))
    [ text; String.concat "\n" (header @ [ "4294967296 stop"; "" ]) ]

(* The console tier across [boundary]: an empty prefix, a frame drawn over the boundary with the
   keys applied past it, and a batch that leaves a gap. *)
let crossing d w h boundary =
  let decode batch = Decode.batch d batch in
  let at n = Clock.add_int boundary n in
  let prefix = ok (decode (Samples.Writer.finish w ~end_:(at (-10)))) in
  Printf.printf "prefix to %s: %d events\n" (show (at (-10))) (List.length prefix.events);
  Samples.Writer.marker w ~cycle:(at (-10)) (Keys { applied = at 3; keys = 1L; modifiers = 1 });
  List.iter
    (fun (r : Samples.record) ->
      Samples.Writer.record w { r with cycle = Clock.add (at (-10)) r.cycle })
    (Stub.Screen.records h);
  let out = ok (decode (Samples.Writer.finish w ~end_:(at 20))) in
  let scans =
    List.filter_map (function Events.Crtc (Scan s) -> Some s.cycle | _ -> None) out.events
  in
  Printf.printf "scans %d, %s-%s\n" (List.length scans)
    (show (List.hd scans))
    (show (List.nth scans (List.length scans - 1)));
  List.iter
    (function
      | Events.Action { marker = Keys k; cycle } ->
          Printf.printf "keys at %s applied %s\n" (show cycle) (show k.applied)
      | _ -> ())
    out.events;
  List.iter
    (function Analysis.Field f -> Option.iter Stub.show (Cells.of_frame f) | _ -> ())
    out.records;
  let gap = Samples.Writer.create ~start:(at 21) h in
  match decode (Samples.Writer.finish gap ~end_:(at 30)) with
  | Ok _ -> print_endline "a gap was accepted"
  | Error m -> print_endline m

let crossings () =
  let h = Samples.header ~tier:Console ~watch:Observe.Watch.monitor in
  let w = Samples.Writer.create h in
  let d = Decode.create ~resolve:(fun ~sha256:_ -> "") h in
  crossing d w h two31;
  crossing d w h two32

(* the injector's deadlines set before a boundary fall after it *)
let deadlines boundary =
  let inj = Inject.create () in
  let now = Clock.add_int boundary (-1000) in
  let step inj ~now requests =
    let inj, out = Inject.step inj ~now ~events:[] ~requests in
    Printf.printf "at %s: %s, next %s\n" (show now)
      (String.concat ", "
         (List.map
            (function
              | Session.Keys { keys; modifiers } -> Printf.sprintf "keys %016Lx %x" keys modifiers
              | Reset -> "reset"
              | Load _ -> "load"
              | Stop -> "stop"
              | Checkpoint _ -> "checkpoint")
            out.actions
         @ List.map Inject.note_to_string out.notes))
      (match Inject.next_deadline inj with Some c -> show c | None -> "none");
    inj
  in
  let inj = step inj ~now [ Policy Game; Tap (Inject.key "A") ] in
  match Inject.next_deadline inj with Some c -> ignore (step inj ~now:c []) | None -> ()

(* Home and Space together: the matrix's first and last bits, 0 and 63 *)
let chord () =
  let bit name =
    match Rk86_spec.Keys.find name with
    | Some (Matrix k) -> Int64.shift_left 1L k
    | _ -> failwith name
  in
  let keys = Int64.logor (bit "home") (bit "space") in
  let header = { Session.image = Session.digest ""; rom = Session.rom_identity; policy = "game" } in
  let lines =
    [
      { Session.cycle = two31; action = Keys { keys; modifiers = 0 } };
      { Session.cycle = two32; action = Stop };
    ]
  in
  let text = Session.print { header; lines } in
  let back = ok (Session.parse text) in
  List.iter
    (fun (l : Session.line) ->
      match l.action with
      | Keys k -> Printf.printf "chord session: %016Lx at %s\n" k.keys (show l.cycle)
      | _ -> ())
    back.lines;
  Printf.printf "chord session reprinted %b\n" (Session.print back = text);
  let h = Samples.header ~tier:Console ~watch:[] in
  let w = Samples.Writer.create h in
  Samples.Writer.marker w ~cycle:two31 (Keys { applied = two31; keys; modifiers = 0 });
  let batch = Samples.Writer.finish w ~end_:two32 in
  match ok (read h batch) with
  | _, [ Marker { marker = Keys k; _ } ] ->
      Printf.printf "chord samples: %016Lx, %s\n" k.keys (hex batch)
  | _ -> print_endline "chord samples: lost"

(* a batch of many events that give no record: a stack of JavaScript holds no frame for each *)
let long_batch () =
  let h = Samples.header ~tier:Console ~watch:[] in
  let w = Samples.Writer.create h in
  for i = 0 to 99_999 do
    let cycle = Clock.of_int i in
    Samples.Writer.marker w ~cycle (Keys { applied = cycle; keys = 0L; modifiers = 0 })
  done;
  let d = Decode.create ~resolve:(fun ~sha256 -> failwith sha256) h in
  let out = ok (Decode.batch d (Samples.Writer.finish w ~end_:(Clock.of_int 100_000))) in
  Printf.printf "long batch: %d events, %d records\n" (List.length out.events)
    (List.length out.records)

(* a run of ticks 9 clocks apart whose stride product passes 2^31 *)
let stride () =
  let module T = Observe.Ticks in
  let t = T.add (T.add T.empty Clock.zero) (Clock.of_int 9) in
  let t = T.extend t 238_609_294 in
  List.iter
    (fun n -> Printf.printf "tick %d at %s\n" n (show (T.cycle t (Clock.of_int n))))
    [ 238_609_294; 238_609_295 ]

(* each counter of the Full tier started just short of 2^31 *)
let seed = Clock.add_int two31 (-2)

let ticks_seed () =
  let module T = Observe.Ticks in
  let t = ref (T.seeded ~count:seed) in
  for i = 0 to 4 do
    t := T.add !t (Clock.add_int two32 (9 * i))
  done;
  List.iter
    (fun i ->
      let n = Clock.add_int seed i in
      Printf.printf "tick %s at %s\n" (show n) (show (T.cycle !t n)))
    [ 0; 2; 4 ]

(* the T-states of [n] fetches of NOP, numbered from 0 *)
let nops n =
  List.concat_map
    (fun i ->
      let frame k ?sync ?dbin ?dout ?din () =
        {
          Frame.n = Clock.of_int ((4 * i) + k);
          time = 0L;
          a = Some i;
          dout;
          din;
          sync = Some (sync = Some true);
          dbin = Some (dbin = Some true);
          wr_n = Some true;
          wait = Some false;
          hlda = Some false;
          inte = Some false;
          ready = Some true;
          hold = Some false;
          int_ = Some false;
          reset = Some false;
          regs = None;
        }
      in
      [ frame 0 ~sync:true ~dout:0xa2 (); frame 1 ~dbin:true (); frame 2 ~din:0 (); frame 3 () ])
    (List.init n Fun.id)

let pipeline_seed ?count ?idx () =
  let t = Pipeline.init ?count ?idx I8080_core.Snapshot.Fetch_accepted in
  let t, events =
    List.fold_left
      (fun (t, acc) f ->
        let t, evs = Pipeline.step t f in
        (t, acc @ evs))
      (t, []) (nops 3)
  in
  List.iter
    (fun e -> Option.iter print_endline (I8080_core.Events.to_text e))
    (events @ Pipeline.finish t)

let run () =
  sha256 ();
  sha1 ();
  empty_batch ();
  far_stop ();
  action_free ();
  crossings ();
  deadlines two31;
  deadlines two32;
  chord ();
  long_batch ();
  stride ();
  ticks_seed ();
  pipeline_seed ~count:seed ();
  pipeline_seed ~idx:seed ()
