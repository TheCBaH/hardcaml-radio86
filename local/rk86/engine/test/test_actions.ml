(* Keys, reset and load as the engine executes them: one clock schedule, the markers of the stream, the
   decoding of a load, and each case replayed from its session log. *)
module Samples = Rk86_observe.Samples
module Events = Rk86_observe.Events
module Analysis = Rk86_observe.Analysis
module Vram = Rk86_observe.Vram
module Stop = Rk86_engine.Stop
module Session = Rk86_engine.Session
module Bundle = Rk86_engine.Bundle
module Decode = Rk86_engine.Decode
module Replay = Rk86_engine.Replay
module Clock = Rk86_clock
module E = Rk86_engine.Cyclesim_engine
open Rk86_engine_fixture.Fixture

let n = Session.load_clocks
let r = Session.reset_clocks
let all_keys = -1L

type run = {
  session : Session.t;
  header : Samples.header;
  batches : string list;
  decoded : Decode.out;  (** of the batches as they came *)
}

let decode ?(initial = "") header batches =
  let d = Decode.create ~image:initial ~resolve:images header in
  let feed, finish = fold_decode d in
  List.iter (fun b -> ignore (feed b)) batches;
  finish ()

(* the engine run to [stop], with [steps] at their clocks (in order), decoded as it goes; a probe sees
   the engine and the decoder *)
let drive ?(tier = Samples.Console) ?(initial = "") ~stop steps =
  let e = E.create ~tier ~images ~image:initial () in
  let d = Decode.create ~image:initial ~resolve:images (E.header e) in
  let feed, finish = fold_decode d in
  let batches = ref [] and lines = ref [] in
  let run_to c =
    while Clock.to_int (E.cycle e) < c do
      let b = E.run e ~clocks:(c - Clock.to_int (E.cycle e)) () in
      batches := b :: !batches;
      ignore (feed b)
    done
  in
  List.iter
    (fun (c, step) ->
      run_to c;
      match step with
      | `Act a ->
          lines := { Session.cycle = Clock.of_int c; action = a } :: !lines;
          E.apply e a
      | `Probe f -> f e d)
    steps;
  run_to stop;
  E.close e;
  let session =
    {
      Session.header = header_of ~initial "monitor";
      lines = List.rev ({ Session.cycle = Clock.of_int stop; action = Stop } :: !lines);
    }
  in
  { session; header = E.header e; batches = List.rev !batches; decoded = finish () }

let bundle ~initial session =
  match Bundle.make session ~images:(initial :: all_images ()) with
  | Ok b -> b
  | Error m -> failwith m

let replay ?(tier = Samples.Console) ?(initial = "") ?slice session =
  let batches = ref [] in
  match
    Replay.run
      (module E)
      ~tier ?slice (bundle ~initial session)
      ~on_batch:(fun b -> batches := b :: !batches)
  with
  | Error m -> failwith m
  | Ok summary ->
      let header = Samples.header ~tier ~watch:Rk86_observe.Observe.Watch.monitor in
      let batches = List.rev !batches in
      (summary, batches, decode ~initial header batches)

let show e =
  match Events.to_text e with
  | Some t -> t
  | None -> Printf.sprintf "@%s (no text)" (Clock.to_string (Events.cycle e))

let first_difference a b =
  let rec go k = function
    | x :: xs, y :: ys -> if x = y then go (k + 1) (xs, ys) else Some (k, x, y)
    | [], [] -> None
    | x :: _, [] -> Some (k, x, x)
    | [], y :: _ -> Some (k, y, y)
  in
  go 0 (a, b)

(* the decoded events and records of two runs, which must not differ *)
let same what (a : Decode.out) (b : Decode.out) =
  (match first_difference a.events b.events with
  | None -> Printf.printf "%s: %d events" what (List.length a.events)
  | Some (k, x, y) -> Printf.printf "%s: events differ at %d: %s | %s" what k (show x) (show y));
  match first_difference a.records b.records with
  | None -> Printf.printf ", %d records, identical\n" (List.length a.records)
  | Some (k, _, _) -> Printf.printf ", records differ at %d\n" k

let actions (o : Decode.out) =
  List.filter_map (function Events.Action _ as e -> Events.to_text e | _ -> None) o.events

let cycles pred (o : Decode.out) =
  List.filter_map (fun e -> if pred e then Some (Clock.to_int (Events.cycle e)) else None) o.events

let pp_cycles l = String.concat "," (List.map string_of_int l)
let reset_cycles = cycles (function Events.Bus (Reset _) -> true | _ -> false)
let release_cycles = cycles (function Events.Reset_release _ -> true | _ -> false)
let print_actions o = List.iter (fun a -> Printf.printf "  %s\n" a) (actions o)

(* a key change off a CPU tick, and a final idle interval *)
let%expect_test "keys_and_final_idle" =
  let down = 433_903 and up = 433_950 in
  let stop = up + 2_000_000 in
  let live =
    drive ~stop
      [
        (down, `Act (Session.Keys { keys = all_keys; modifiers = 0 }));
        (up, `Act (Session.Keys { keys = 0L; modifiers = 0 }));
      ]
  in
  print_actions live.decoded;
  let summary, _, again = replay ~slice:333_333 live.session in
  Printf.printf "replay ends at %s, the stop is at %d\n" (Clock.to_string summary.end_) stop;
  same "replay" live.decoded again;
  let frames_after =
    List.length
      (List.filter
         (function Events.Crtc (Frame { cycle; _ }) -> Clock.to_int cycle > up | _ -> false)
         live.decoded.events)
  in
  Printf.printf "frames after the last action: %d\n" frames_after;
  [%expect
    {|
      @433903 action keys applied=433903 keys=ffffffffffffffff modifiers=0
      @433950 action keys applied=433950 keys=0000000000000000 modifiers=0
    replay ends at 2433950, the stop is at 2433950
    replay: 179498 events, 423 records, identical
    frames after the last action: 6
    |}]

(* a reset with a key held over it *)
let%expect_test "reset_over_held_key" =
  let stop = 470_000 in
  let live =
    drive ~stop
      [
        (433_903, `Act (Session.Keys { keys = all_keys; modifiers = 0 }));
        (440_001, `Act Session.Reset);
        (440_005 + 1, `Act (Session.Keys { keys = key "A"; modifiers = 0 }));
      ]
  in
  print_actions live.decoded;
  Printf.printf "bus reset at %s, release at %s\n"
    (pp_cycles (reset_cycles live.decoded))
    (pp_cycles (release_cycles live.decoded));
  let _, _, again = replay ~slice:12_345 live.session in
  same "replay" live.decoded again;
  [%expect
    {|
      @433903 action keys applied=433903 keys=ffffffffffffffff modifiers=0
      @440001 action reset
      @440001 action keys applied=440001 keys=0000000000000000 modifiers=0
      @440006 action keys applied=440006 keys=0000000200000000 modifiers=0
    bus reset at 0,440001, release at 4,440005
    replay: 34606 events, 36 records, identical
    |}]

let refused f =
  match f () with () -> print_endline "accepted" | exception Invalid_argument m -> print_endline m

let%expect_test "window" =
  let e = E.create ~tier:Console ~images ~image:"" () in
  let run c =
    let clocks = c - Clock.to_int (E.cycle e) in
    if clocks > 0 then ignore (E.run e ~clocks ())
  in
  let keys = Session.Keys { keys = 1L; modifiers = 0 } in
  (* the cold boot window is [0, 4] *)
  run 4;
  refused (fun () -> E.apply e keys);
  refused (fun () -> E.apply e Reset);
  run 5;
  E.apply e keys;
  run 10;
  (* the clock of keys is not the clock of a reset *)
  refused (fun () ->
      E.apply e keys;
      E.apply e Reset);
  run 20;
  E.apply e Reset;
  refused (fun () -> E.apply e Reset);
  refused (fun () -> E.apply e keys);
  run 24;
  refused (fun () -> E.apply e keys);
  run 25;
  E.apply e keys;
  (* a load whose image is not there, or is not the one named *)
  refused (fun () -> E.apply e (Load { sha256 = String.make 64 '0'; entry = 0 }));
  run 30;
  refused (fun () ->
      let e = E.create ~tier:Console ~images:(fun ~sha256:_ -> "other") ~image:"" () in
      ignore (E.run e ~clocks:10 ());
      E.apply e (Load { sha256 = program_sha; entry = 0 }));
  E.apply e (Load { sha256 = program_sha; entry = 0 });
  run (30 + n + r - 1);
  refused (fun () -> E.apply e keys);
  run (30 + n + r + 1);
  E.apply e keys;
  print_endline "done";
  [%expect
    {|
    Rk86_engine.apply: keys at 4 inside the RESET window [0, 4]
    Rk86_engine.apply: reset or load at 4 inside the RESET window [0, 4]
    Rk86_engine.apply: reset or load at 10, the clock of keys
    Rk86_engine.apply: reset or load at 20 inside the RESET window [20, 24]
    Rk86_engine.apply: keys at 20 inside the RESET window [20, 24]
    Rk86_engine.apply: keys at 24 inside the RESET window [20, 24]
    no image 0000000000000000000000000000000000000000000000000000000000000000
    image 945e12a57b505d6d6cf4aa5a8c1108615bc5b0ea72f27114bf51a86fcc4b77a9: the contents have the digest d9298a10d1b0735837dc4bd85dac641b0f3cef27a47e5d53a54f2f3f5b2fcffa
    Rk86_engine.apply: keys at 32801 inside the RESET window [30, 32802]
    done
    |}]

(* the schedule of a load: byte 0 on its first clock, byte 7fff on the last of 32,768, RESET falling
   4 clocks after, and the markers around them *)
let%expect_test "load_schedule" =
  let image first last =
    let b = Bytes.make Rk86.Ram.words '\000' in
    Bytes.set b 0 first;
    Bytes.set b (Rk86.Ram.words - 1) last;
    register (Bytes.to_string b)
  in
  let initial = image (Char.chr 0x11) (Char.chr 0x22) and loaded = image '\xa5' '\x5a' in
  let c = 10 in
  let bytes name e =
    let ram = Option.get (E.ram e) in
    Printf.printf "%s: byte 0 %02x, byte 7ffe %02x, byte 7fff %02x\n" name (ram 0) (ram 0x7ffe)
      (ram 0x7fff)
  in
  let probe at = (at, `Probe (fun e _ -> bytes (Printf.sprintf "%d clocks run" at) e)) in
  let live =
    drive ~initial
      ~stop:(c + n + r + 20)
      [
        probe c;
        (c, `Act (Session.Load { sha256 = Session.digest loaded; entry = 0 }));
        probe (c + 1);
        probe (c + n - 1);
        probe (c + n);
        probe (c + n + r);
      ]
  in
  print_actions live.decoded;
  Printf.printf "bus reset at %s, release at %s\n"
    (pp_cycles (reset_cycles live.decoded))
    (pp_cycles (release_cycles live.decoded));
  let _, _, again = replay ~initial ~slice:7_000 live.session in
  same "replay" live.decoded again;
  [%expect
    {|
    10 clocks run: byte 0 11, byte 7ffe 00, byte 7fff 22
    11 clocks run: byte 0 a5, byte 7ffe 00, byte 7fff 22
    32777 clocks run: byte 0 a5, byte 7ffe 00, byte 7fff 22
    32778 clocks run: byte 0 a5, byte 7ffe 00, byte 7fff 5a
    32782 clocks run: byte 0 a5, byte 7ffe 00, byte 7fff 5a
      @10 action load-start bd1f6697602a2714df625b6ea0a450c901700d3a795da1d37878f262816110d2
      @10 action keys applied=10 keys=0000000000000000 modifiers=0
      @32782 action load-done bd1f6697602a2714df625b6ea0a450c901700d3a795da1d37878f262816110d2
    bus reset at 0,10, release at 4,32782
    replay: 8 events, 0 records, identical
    |}]

(* a load in the middle of a field, in a Full stream cut at different places: inside the load, between
   its last byte and the release, and with the release at the start of a batch or at the end of one *)
let%expect_test "load_batch_splits" =
  let c = 10 in
  let stop = c + n + r + 3_000 in
  let load = (c, `Act (Session.Load { sha256 = program_sha; entry = 0 })) in
  let probe at = (at, `Probe (fun _ _ -> ())) in
  let whole = drive ~tier:Full ~stop [ load ] in
  print_actions whole.decoded;
  let writes_after_release =
    List.length
      (List.filter
         (function
           | Events.Bus (Commit { write = Some true; cycle; _ }) -> Clock.to_int cycle >= c + n + r
           | _ -> false)
         whole.decoded.events)
  in
  Printf.printf "bus writes after the release: %d, batches %d\n" writes_after_release
    (List.length whole.batches);
  let first_write =
    List.find_map
      (function
        | Events.Bus (Commit { write = Some true; cycle; _ }) when Clock.to_int cycle >= c + n + r
          ->
            Some (Clock.to_int cycle)
        | _ -> None)
      whole.decoded.events
  in
  Printf.printf "first write after the release at +%d\n" (Option.get first_write - (c + n + r));
  List.iter
    (fun (name, cuts) ->
      let split = drive ~tier:Full ~stop (load :: List.map probe cuts) in
      same name whole.decoded split.decoded;
      Printf.printf "  %d batches\n" (List.length split.batches))
    [
      ("inside the load", [ c + 1; 1_000; 20_000 ]);
      ("last byte to release", [ c + n; c + n + 2 ]);
      ("release starts a batch", [ c + n + r ]);
      ("release ends a batch", [ c + n + r + 1 ]);
      ("before the release", [ c + n + r - 1 ]);
      ("both in one, split before the load", [ 5; 8 ]);
    ];
  [%expect
    {|
      @10 action load-start 945e12a57b505d6d6cf4aa5a8c1108615bc5b0ea72f27114bf51a86fcc4b77a9
      @10 action keys applied=10 keys=0000000000000000 modifiers=0
      @32782 action load-done 945e12a57b505d6d6cf4aa5a8c1108615bc5b0ea72f27114bf51a86fcc4b77a9
    bus writes after the release: 11, batches 2
    first write after the release at +278
    inside the load: 482 events, 2 records, identical
      5 batches
    last byte to release: 482 events, 2 records, identical
      4 batches
    release starts a batch: 482 events, 2 records, identical
      3 batches
    release ends a batch: 482 events, 2 records, identical
      3 batches
    before the release: 482 events, 2 records, identical
      3 batches
    both in one, split before the load: 482 events, 2 records, identical
      2 batches
    |}]

(* the monitor clears the video RAM from its last cell at about 439,000, at every boot. A load puts a
   byte of its own there and forgets that write; a reset after it keeps the next. *)
let%expect_test "vram_after_load" =
  let cell = (29, 77) in
  let addr = Vram.base + (fst cell * Vram.columns) + snd cell in
  let initial = "" in
  let image =
    let b = Bytes.make Rk86.Ram.words '\000' in
    Bytes.set b addr '\x77';
    register (Bytes.to_string b)
  in
  let c = 450_001 and c2 = 1_000_001 in
  let seen name at e d =
    ignore (e : E.t);
    let v = Analysis.vram (Decode.analysis d) in
    let row, column = cell in
    Printf.printf "%s (clock %d): byte %s, written %s\n" name at
      (match Vram.byte v ~row ~column with Some b -> Printf.sprintf "%02x" b | None -> "unknown")
      (match Vram.written v ~row ~column with Some c -> Clock.to_string c | None -> "no")
  in
  let probe name at = (at, `Probe (seen name at)) in
  let live =
    drive ~tier:Full ~initial ~stop:(c2 + 100)
      [
        probe "before the load" c;
        (c, `Act (Session.Load { sha256 = Session.digest image; entry = 0 }));
        probe "after the load" (c + n + r + 1);
        (c2, `Act Session.Reset);
        probe "after the reset" (c2 + 10);
      ]
  in
  let writes =
    List.filter_map
      (function
        | Analysis.Vram_write w when (w.row, w.column) = cell -> Some (Clock.to_int w.cycle)
        | _ -> None)
      live.decoded.records
  in
  Printf.printf "writes of the cell at %s\n" (pp_cycles writes);
  let _, _, again = replay ~tier:Full ~slice:100_000 live.session in
  same "replay" live.decoded again;
  [%expect
    {|
    before the load (clock 450001): byte 00, written 439635
    after the load (clock 482774): byte 77, written no
    after the reset (clock 1000011): byte 00, written 922404
    writes of the cell at 439635,922404
    replay: 176055 events, 669 records, identical
    |}]

(* a load in the middle of a field, then G and Return typed as the monitor takes them, start the
   program: its marker is on the screen *)
let%expect_test "load_and_launch" =
  let live = record (module E) ~tier:Console ~load_at:100_001 in
  Printf.printf "the cell before the program: %S, after: %S\n" live.before live.after;
  print_actions live.decoded;
  let stop =
    Clock.to_int Session.(List.find (fun (l : line) -> l.action = Stop) live.session.lines).cycle
  in
  Printf.printf "ended at %d, %d lines, ready at %d\n" stop (List.length live.session.lines)
    live.ready;
  Printf.printf "log parses back: %b\n"
    (Session.parse (Session.print live.session) = Ok live.session);
  let summary, _, again = replay ~slice:150_000 live.session in
  Printf.printf "replay ends at %s\n" (Clock.to_string summary.end_);
  same "replay" live.decoded again;
  [%expect
    {|
    the cell before the program: "\000\000\000\000\000\000\000\000", after: "LOADED01"
      @100001 action load-start 945e12a57b505d6d6cf4aa5a8c1108615bc5b0ea72f27114bf51a86fcc4b77a9
      @100001 action keys applied=100001 keys=0000000000000000 modifiers=0
      @132773 action load-done 945e12a57b505d6d6cf4aa5a8c1108615bc5b0ea72f27114bf51a86fcc4b77a9
      @2090219 action keys applied=2090219 keys=0000008000000000 modifiers=0
      @2844959 action keys applied=2844959 keys=0000000000000000 modifiers=0
      @2857604 action keys applied=2857604 keys=0000000000000400 modifiers=0
      @3668891 action keys applied=3668891 keys=0000000000000000 modifiers=0
    ended at 3868891, 6 lines, ready at 2090218
    log parses back: true
    replay ends at 3868891
    replay: 283887 events, 687 records, identical
    |}]

(* a replay from a bundle, from explicit images, and from logs it refuses *)
let%expect_test "replay_forms" =
  let c = 10 in
  let stop = c + n + r + 500 in
  let live =
    drive ~stop
      [
        (c, `Act (Session.Load { sha256 = program_sha; entry = 0 }));
        (c + n + r + 100, `Act (Session.Keys { keys = 1L; modifiers = 0 }));
        (c + n + r + 200, `Act (Session.Checkpoint "later"));
      ]
  in
  let dir = Filename.temp_dir "rk86-replay" "" in
  let finally () = ignore (Sys.command ("rm -rf " ^ Filename.quote dir)) in
  Fun.protect ~finally (fun () ->
      let at f = Filename.concat dir f in
      let images = [ ""; program ] in
      (match Bundle.save ~dir:(at "bundle") live.session ~images with
      | Ok () -> ()
      | Error m -> failwith m);
      Out_channel.with_open_bin (at "session.log") (fun oc ->
          output_string oc (Session.print live.session));
      Out_channel.with_open_bin (at "program.bin") (fun oc -> output_string oc program);
      Out_channel.with_open_bin (at "initial.bin") (fun oc -> output_string oc "");
      let batches bundle =
        let l = ref [] in
        match
          Replay.run (module E) ~tier:Console ~slice:5_000 bundle ~on_batch:(fun b -> l := b :: !l)
        with
        | Ok s -> Ok (s, List.rev !l)
        | Error m -> Error m
      in
      let get = function Ok b -> b | Error m -> failwith m in
      let from_dir = get (Bundle.open_ (at "bundle")) in
      let from_files =
        get
          (Bundle.of_files ~session:(at "session.log")
             ~images:[ at "initial.bin"; at "program.bin" ])
      in
      let s1, b1 = get (batches from_dir) and s2, b2 = get (batches from_files) in
      Printf.printf "bundle and explicit images: same batches %b, end %s, checkpoints %s\n"
        (b1 = b2) (Clock.to_string s1.end_)
        (String.concat "," (List.map (fun (n, c) -> n ^ "@" ^ Clock.to_string c) s2.checkpoints));
      (* the stream of the replay is the live engine's, whatever the split *)
      let same_events = (decode live.header b1).events = live.decoded.events in
      Printf.printf "events as the live run's: %b\n" same_events;
      (* an image missing: nothing runs *)
      (match Bundle.of_files ~session:(at "session.log") ~images:[ at "initial.bin" ] with
      | Ok _ -> print_endline "opened"
      | Error m -> Printf.printf "explicit: %s\n" m);
      Sys.remove (at "bundle/images/" ^ program_sha ^ ".bin");
      (match Bundle.open_ (at "bundle") with
      | Ok _ -> print_endline "opened"
      | Error m -> Printf.printf "bundle: %s\n" m);
      (* a log without stop, and for other ROMs *)
      let refuse session =
        match Bundle.make session ~images with
        | Error m -> print_endline m
        | Ok b -> (
            match batches b with Ok _ -> print_endline "replayed" | Error m -> print_endline m)
      in
      refuse
        {
          live.session with
          lines = List.filter (fun (l : Session.line) -> l.action <> Stop) live.session.lines;
        };
      refuse { live.session with header = { live.session.header with rom = "other roms" } });
  [%expect
    {|
    bundle and explicit images: same batches true, end 33282, checkpoints later@32982
    events as the live run's: true
    explicit: image 945e12a57b505d6d6cf4aa5a8c1108615bc5b0ea72f27114bf51a86fcc4b77a9 is missing
    bundle: image 945e12a57b505d6d6cf4aa5a8c1108615bc5b0ea72f27114bf51a86fcc4b77a9 is missing
    the session log has no stop
    the session is for the ROMs "other roms", not "emu80v4 6b19c0d monitor-sha1 8f3d472203e550e9854dd79e1f44628635581ed0 font-sha1 8652787603bee9b4da204745e3b2aa07a4783dfc"
    |}]
