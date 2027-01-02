(* The console's loop over an engine with scripted input: what it shows, logs and notes at fixed
   clocks must depend on neither the slice nor the build. *)
module Clock = Rk86_clock
module Events = Rk86_stream.Events
module Samples = Rk86_stream.Samples
module Session = Rk86_session.Session
module Decode = Rk86_session.Decode
module Analysis = Rk86_stream.Analysis
module Cells = Rk86_console_core.Cells
module Glyphs = Rk86_console_core.Glyphs
module Inject = Rk86_console_core.Inject

(* at 100: a star, a key from the monitor echoed, and back to the monitor *)
let entry = 0x100

let program =
  String.make entry '\000' ^ "\x0e\x2a\xcd\x09\xf8\xcd\x03\xf8\x4f\xcd\x09\xf8\xc3\x6c\xf8"

let sha256 = Session.digest program
let key = Inject.key
let taps names = List.map (fun n -> Inject.Tap (key n)) names

let event_text e =
  match (e, Events.to_text e) with
  | _, Some s -> Some s
  | Events.Action { cycle; marker }, None ->
      let what =
        match marker with
        | Samples.Keys { applied; keys; modifiers } ->
            Printf.sprintf "keys %Lx %x applied %s" keys modifiers (Clock.to_string applied)
        | Reset -> "reset"
        | Load_start _ -> "load start"
        | Load_done _ -> "load done"
      in
      Some (Clock.to_string cycle ^ " " ^ what)
  | _ -> None

module Make
    (E : Callscript.Seeded)
    (Env : sig
      val now_ms : unit -> float
    end) =
struct
  (* the loop keeps its engine to itself; the seed needs it *)
  module Tracked = struct
    include E

    let made = ref None

    (* the batch of the last run: none when only the injector stepped *)
    let sent = ref None

    let create ~tier ?watch ?images ~image () =
      let t = E.create ~tier ?watch ?images ~image () in
      made := Some t;
      t

    let run t ~clocks ?stop () =
      let data = E.run t ~clocks ?stop () in
      sent := Some data;
      data
  end

  module Loop = Rk86_console_core.Loop.Make (Tracked)

  type run = {
    loop : Loop.t;
    live : bool;  (** by [live_round], which gives no events *)
    beside : Decode.t;  (** of a general run: fed the same batches by [live_batch] *)
    events : Buffer.t;
    mutable count : int;
    mutable states : string list;  (** at each checkpoint, newest first *)
  }

  let create ~live ~slice ~adaptive =
    let images ~sha256:s = if s = sha256 then program else failwith ("no image " ^ s) in
    let loop = Loop.create ~images ~slice ~adaptive ~now_ms:Env.now_ms () in
    let beside = Decode.create ~resolve:images (E.header (Option.get !Tracked.made)) in
    { loop; live; beside; events = Buffer.create (1 lsl 16); count = 0; states = [] }

  let at r clock requests = List.iter (fun q -> Loop.script r.loop ~at:clock (Request q)) requests

  let show r name =
    Printf.printf "@%s %s: frame %d, %d events %s\n"
      (Clock.to_string (Loop.cycle r.loop))
      name (Loop.frames r.loop) r.count
      (I8080_core.Sha256.hex (Buffer.contents r.events));
    (* each checkpoint digests the events since the one before *)
    Buffer.clear r.events;
    let c = Option.get (Loop.cells r.loop) in
    let flags = Buffer.create 4096 in
    for row = 0 to c.rows - 1 do
      let cell column = Cells.cell c ~row ~column in
      let glyph column =
        let x = cell column in
        List.iter
          (fun b -> Buffer.add_char flags (if b then '1' else '0'))
          [ x.blank; x.reverse; x.underline; x.highlight ];
        if x.blank then " " else Glyphs.of_code x.code
      in
      (* the glyphs are UTF-8, which the builds print differently: compare their bytes *)
      print_endline ("|" ^ String.escaped (String.concat "" (List.init c.columns glyph)) ^ "|")
    done;
    let cursor =
      match c.cursor with Some (row, col) -> Printf.sprintf "%d,%d" row col | None -> "none"
    in
    Printf.printf "cursor %s flags %s\n" cursor (I8080_core.Sha256.hex (Buffer.contents flags))

  (* what both kinds of round must leave alike *)
  let state r =
    let cells = Option.get (Loop.cells r.loop) in
    let all =
      List.init (cells.rows * cells.columns) (fun i ->
          let x = Cells.cell cells ~row:(i / cells.columns) ~column:(i mod cells.columns) in
          let flag b = if b then '1' else '0' in
          Printf.sprintf "%d%c%c%c%c"
            (Option.value x.code ~default:(-1))
            (flag x.blank) (flag x.reverse) (flag x.underline) (flag x.highlight))
    in
    let pair = function Some (a, b) -> Printf.sprintf "%d,%d" a b | None -> "none" in
    String.concat "\n"
      ([
         Clock.to_string (Loop.cycle r.loop);
         string_of_int (Loop.frames r.loop);
         Clock.to_string (Option.get (Loop.frame_clock r.loop));
         Printf.sprintf "%dx%d cursor %s" cells.rows cells.columns (pair cells.cursor);
         String.concat " " all;
         Session.print (Loop.session r.loop);
       ]
      @ List.map Inject.note_to_string (Loop.notes r.loop))

  (* the batch of a round through [live_batch], against what the round gave *)
  let beside r (batch : Loop.batch) =
    let check what ok =
      if not ok then
        failwith
          (Printf.sprintf "live_batch gives other %s before clock %s" what
             (Clock.to_string (Loop.cycle r.loop)))
    in
    match !Tracked.sent with
    | None -> check "events" (batch.events = [])
    | Some data -> (
        match Decode.live_batch r.beside data with
        | Error m -> failwith ("live_batch: " ^ m)
        | Ok out ->
            let control = function Events.Crtc (Scan _) -> false | _ -> true in
            let field = function Analysis.Field f -> Some f | _ -> None in
            check "events" (out.controls = List.filter control batch.events);
            check "fields" (out.fields = List.filter_map field batch.records))

  (* to the clock [until], which the script holds the loop to *)
  let to_checkpoint r name until =
    Loop.script r.loop ~at:until (Action (Checkpoint name));
    while r.live && Clock.O.(Loop.cycle r.loop < until) do
      ignore (Loop.live_round r.loop)
    done;
    while Clock.O.(Loop.cycle r.loop < until) do
      Tracked.sent := None;
      let batch = Loop.round r.loop in
      beside r batch;
      List.iter
        (fun e ->
          Option.iter
            (fun s ->
              r.count <- r.count + 1;
              Buffer.add_string r.events s;
              Buffer.add_char r.events '\n')
            (event_text e))
        batch.events
    done;
    r.states <- state r :: r.states;
    if not r.live then show r name

  let finish r ~accepted =
    let notes = Loop.notes r.loop in
    if not r.live then begin
      print_string (Session.print (Loop.session r.loop));
      List.iter (fun n -> print_endline (Inject.note_to_string n)) notes
    end;
    let taken =
      List.length
        (List.filter
           (fun (n : Inject.note) -> match n.what with Accepted _ -> true | _ -> false)
           notes)
    in
    if taken < accepted then failwith (Printf.sprintf "the guest took %d keys of %d" taken accepted);
    Loop.close r.loop;
    List.rev r.states

  (* the script by [round], then by [live_round] *)
  let both script =
    let general = script ~live:false in
    List.iteri
      (fun i (g, l) ->
        if g <> l then failwith (Printf.sprintf "live_round: another state at checkpoint %d" i))
      (List.combine general (script ~live:true))

  (* typing, a tape load and launch, a key to the program, a reset and a chord *)
  let session ~slice ~adaptive =
    both @@ fun ~live ->
    let r = create ~live ~slice ~adaptive in
    let c = Clock.of_int in
    at r (c 0) (taps [ "D"; "0"; ","; "1"; "enter" ]);
    to_checkpoint r "typed" (c 7_000_000);
    at r (c 7_000_000) [ Load { sha256; entry }; Launch (Inject.launch_keys entry) ];
    to_checkpoint r "launched" (c 13_000_000);
    at r (c 13_000_000) [ Press (key "A") ];
    at r (c 14_000_000) [ Release (key "A") ];
    to_checkpoint r "echoed" (c 15_000_000);
    at r (c 15_000_000) [ Reset ];
    to_checkpoint r "reset" (c 16_000_000);
    at r (c 16_000_000) [ Policy Game; Press (key "home"); Press (key "space") ];
    to_checkpoint r "chord" (c 16_500_000);
    at r (c 17_000_000) [ Release (key "home"); Release (key "space") ];
    to_checkpoint r "end" (c 18_000_000);
    finish r ~accepted:10

  (* the counter moved to just under [boundary] on an idle monitor: keys whose deadlines are past
     it, then a reset *)
  let seeded ~boundary ~slice ~adaptive =
    both @@ fun ~live ->
    let r = create ~live ~slice ~adaptive in
    let near offset = Clock.of_int64 (Int64.add boundary (Int64.of_int offset)) in
    at r Clock.zero (taps [ "D" ]);
    to_checkpoint r "ready" (Clock.of_int 5_000_000);
    E.seed (Option.get !Tracked.made) (near (-2_000_000));
    at r (near (-100_000)) (taps [ "0"; ","; "1"; "F"; "enter" ]);
    to_checkpoint r "crossed" (near 5_000_000);
    at r (near 5_000_000) [ Reset ];
    to_checkpoint r "end" (near 6_000_000);
    finish r ~accepted:6
end
