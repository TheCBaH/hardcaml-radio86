(* Keys, reset and load on every engine: the schedule of a load, with the RAM as it is after chosen
   clocks, and a session that loads a program and starts it, replayed from its log. *)
module Events = Rk86_observe.Events
module Samples = Rk86_observe.Samples
module Session = Rk86_engine.Session
module Bundle = Rk86_engine.Bundle
module Decode = Rk86_engine.Decode
module Replay = Rk86_engine.Replay
module Fixture = Rk86_engine_fixture.Fixture

let n = Session.load_clocks
let r = Session.reset_clocks

(* the engine run to [stop], with [steps] at their clocks: an action, or a read of the RAM (where the
   engine has it) at some addresses *)
let drive ~tier ~image engine ~stop steps =
  let t = Runs.create ~image ~tier engine in
  let events = ref [] and reads = ref [] in
  let run_to c =
    while t.cycle () < c do
      events := List.rev_append (Runs.step t ~clocks:(c - t.cycle ())) !events
    done
  in
  List.iter
    (fun (c, step) ->
      run_to c;
      match step with
      | `Act a -> t.apply a
      | `Read addresses ->
          reads := (c, Option.map (fun ram -> List.map ram addresses) (t.ram ())) :: !reads)
    steps;
  run_to stop;
  events := List.rev_append (Runs.finish t) !events;
  (List.rev !events, List.rev !reads)

let schedule () =
  let image first last =
    let b = Bytes.make Rk86.Ram.words '\000' in
    Bytes.set b 0 first;
    Bytes.set b (Rk86.Ram.words - 1) last;
    Fixture.register (Bytes.to_string b)
  in
  let initial = image '\x11' '\x22' and loaded = image '\xa5' '\x5a' in
  let c = 10 in
  let release = c + n + r in
  let at = [ 0; 0x7ffe; 0x7fff ] in
  let steps =
    [
      (c, `Act (Session.Load { sha256 = Session.digest loaded; entry = 0 }));
      (c + 1, `Read at);
      (c + n - 1, `Read at);
      (c + n, `Read at);
      (release, `Read at);
      (release + 100, `Act (Session.Keys { keys = 1L; modifiers = 0 }));
      (release + 1_000, `Act Session.Reset);
      (release + 1_000 + r + 1, `Act (Session.Keys { keys = 2L; modifiers = 0 }));
    ]
  in
  let stop = release + 4_000 in
  List.iter
    (fun (tier_name, tier) ->
      let reference, ram = drive ~tier ~image:initial Runs.cyclesim ~stop steps in
      let marked =
        List.exists
          (function
            | Events.Action { cycle; marker = Load_done _ } -> Rk86_clock.to_int cycle = release
            | _ -> false)
          reference
      in
      if not marked then failwith "schedule: the load is not done at the release clock";
      if List.exists (fun (_, v) -> v = None) ram then failwith "schedule: Cyclesim reads no RAM";
      List.iter
        (fun ((name, _) as engine) ->
          let (events, other), seconds =
            Runs.time (fun () -> drive ~tier ~image:initial engine ~stop steps)
          in
          Runs.same ~what:"load schedule" ~reference:"cyclesim" ~other:name reference events;
          if name <> "c" && other <> ram then
            failwith (Printf.sprintf "schedule: the RAM of %s is not Cyclesim's" name);
          Printf.printf
            "load schedule %s tier, %s: %d events and the RAM at 4 clocks identical, %.1f s\n%!"
            tier_name name (List.length events) seconds)
        [ Runs.c; Runs.verilator; Runs.batched ])
    [ ("console", Samples.Console); ("full", Samples.Full) ]

(* a last action, then two million clocks of nothing but the machine: every engine ends at the stop and
   sees the same frames of the tail *)
let idle () =
  let down = 433_903 and up = 433_950 in
  let stop = up + 2_000_000 in
  let steps =
    [
      (down, `Act (Session.Keys { keys = -1L; modifiers = 0 }));
      (up, `Act (Session.Keys { keys = 0L; modifiers = 0 }));
    ]
  in
  let frames events =
    List.length
      (List.filter
         (function Events.Crtc (Frame { cycle; _ }) -> Rk86_clock.to_int cycle > up | _ -> false)
         events)
  in
  let reference, _ = drive ~tier:Console ~image:"" Runs.cyclesim ~stop steps in
  if frames reference = 0 then failwith "idle: no frame in the tail";
  List.iter
    (fun ((name, _) as engine) ->
      let (events, _), seconds =
        Runs.time (fun () -> drive ~tier:Console ~image:"" engine ~stop steps)
      in
      Runs.same ~what:"final idle" ~reference:"cyclesim" ~other:name reference events;
      Printf.printf "final idle %s: %d frames in the tail, %d events identical, %.1f s\n%!" name
        (frames events) (List.length events) seconds)
    [ Runs.verilator; Runs.batched ]

(* the session of the fixture, recorded on Cyclesim and replayed from its log on the faster engines (hardcaml_c
   takes over a minute and has the schedule test) *)
let launch () =
  let reference, seconds =
    Runs.time (fun () -> Fixture.record (snd Runs.cyclesim) ~tier:Console ~load_at:100_001)
  in
  if reference.after <> Fixture.marker then failwith "launch: the program did not run on Cyclesim";
  Printf.printf "launch cyclesim: marker %S after %S, %d lines, %.1f s\n%!" reference.after
    reference.before
    (List.length reference.session.lines)
    seconds;
  let bundle =
    match Bundle.make reference.session ~images:[ ""; Fixture.program ] with
    | Ok b -> b
    | Error m -> failwith m
  in
  let stop =
    (List.find (fun (l : Session.line) -> l.action = Stop) reference.session.lines).cycle
  in
  let replay ~tier engine =
    let d =
      Decode.create ~resolve:(Bundle.resolve bundle)
        (Samples.header ~tier ~watch:Rk86_observe.Observe.Watch.monitor)
    in
    let feed, finish = Fixture.fold_decode d in
    match Replay.run engine ~tier ~slice:400_000 bundle ~on_batch:(fun b -> ignore (feed b)) with
    | Ok s -> (s, finish ())
    | Error m -> failwith m
  in
  List.iter
    (fun ((name, engine) as e) ->
      ignore e;
      let (summary, decoded), seconds = Runs.time (fun () -> replay ~tier:Console engine) in
      if Rk86_clock.O.(summary.end_ <> stop) then
        failwith (name ^ ": the replay does not end at the stop");
      if decoded.events <> reference.decoded.events then
        failwith (Printf.sprintf "launch: the events of %s differ from Cyclesim's" name);
      if decoded.records <> reference.decoded.records then
        failwith (Printf.sprintf "launch: the records of %s differ from Cyclesim's" name);
      Printf.printf "launch %s replay: %d events, %d records identical, ends at %s, %.1f s\n%!" name
        (List.length decoded.events) (List.length decoded.records)
        (Rk86_clock.to_string summary.end_)
        seconds)
    [ Runs.verilator; Runs.batched ];
  (* the program's writes to the screen are in the records of a Full stream *)
  let _, decoded = replay ~tier:Full (snd Runs.batched) in
  let written =
    List.filter_map
      (function
        | Rk86_observe.Analysis.Vram_write { addr; data = Some d; _ }
          when d <> 0 && addr >= Fixture.marker_addr
               && addr < Fixture.marker_addr + String.length Fixture.marker ->
            Some (Char.chr d)
        | _ -> None)
      decoded.records
  in
  let text = String.of_seq (List.to_seq written) in
  if text <> Fixture.marker then failwith (Printf.sprintf "launch: the screen got %S" text);
  Printf.printf "launch batched, full tier: the program wrote %S\n%!" text

(* A tape (zeros with its payload) loaded over a RAM of nonzero bytes, on an engine that reads its RAM and
   on one that cannot (hardcaml_c): the image of the load has the same digest on both, and after
   Load_done their decoded screen and monitor models are the same. The models, not the engines, hold
   what the console shows. *)
let tape_over_nonzero () =
  let image = Fixture.tape_image in
  let sha256 = Session.digest image in
  let initial = Fixture.register Rk86.Scenario.nonzero_image in
  let at = 50_000 in
  let release = at + n + r in
  let stop = release + 2_800_000 in
  let run (module E : Rk86_engine.Engine.S) =
    let e = E.create ~tier:Full ~images:Fixture.images ~image:initial () in
    let d = Decode.create ~image:initial ~resolve:Fixture.images (E.header e) in
    let feed, finish = Fixture.fold_decode d in
    let run_to c =
      while Rk86_clock.to_int (E.cycle e) < c do
        ignore (feed (E.run e ~clocks:(min 250_000 (c - Rk86_clock.to_int (E.cycle e))) ()))
      done
    in
    run_to at;
    E.apply e (Load { sha256; entry = 0 });
    run_to stop;
    let analysis = Decode.analysis d in
    let readable = E.ram e <> None in
    let out = finish () in
    E.close e;
    (readable, out, analysis)
  in
  let state a =
    let monitor = Rk86_observe.Analysis.monitor a in
    ( Rk86_observe.Vram.text (Rk86_observe.Analysis.vram a),
      List.init 0xd0 (fun k -> Rk86_observe.Monitor.byte monitor (0x7600 + k)) )
  in
  let (readable, reference, a), seconds = Runs.time (fun () -> run (snd Runs.cyclesim)) in
  let (readless, other, b), seconds' = Runs.time (fun () -> run (snd Runs.c)) in
  if not (readable && not readless) then
    failwith "tape load: not one engine that reads and one that cannot";
  let digests (o : Decode.out) =
    List.filter_map
      (function
        | Events.Action { marker = Load_start { sha256 }; _ }
        | Events.Action { marker = Load_done { sha256 }; _ } ->
            Some sha256
        | _ -> None)
      o.events
  in
  if digests reference <> [ sha256; sha256 ] || digests other <> [ sha256; sha256 ] then
    failwith "tape load: the image of the load has another digest on an engine";
  Runs.same ~what:"tape load" ~reference:"cyclesim" ~other:"c" reference.events other.events;
  if state a <> state b then failwith "tape load: the screen or monitor model of hardcaml_c differs";
  let lines, bytes = state a in
  if List.for_all (fun l -> String.trim l = "") lines || List.for_all (( = ) (Some 0)) bytes then
    failwith "tape load: the monitor did not boot after the load";
  Printf.printf
    "tape load over a nonzero RAM: digest of the load equal on both, screen and monitor models \
     equal after Load_done, %.1f s and %.1f s\n\
     %!"
    seconds seconds'
