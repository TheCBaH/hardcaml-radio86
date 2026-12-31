(* The loop over an engine at several slice sizes (design 9): scripted input at fixed clocks, run with a slice of
   1 clock (around every action of the reference run, where a boundary can matter), 997 and 160,000. The
   session log, the notes and the markers must not depend on the slice, and a replay of the log must give the
   events the live run gave. *)
module Events = Rk86_observe.Events
module Samples = Rk86_observe.Samples
module Session = Rk86_engine.Session
module Bundle = Rk86_engine.Bundle
module Decode = Rk86_engine.Decode
module Fixture = Rk86_engine_fixture.Fixture
open Rk86_console_lib

let getc = Harness.getc
let taken = Harness.taken
let ms = Inject.ms
let key = Inject.key

(* mvi a,0; sta 8000; lda 8001; jmp 0: the guest of the polling scenarios of {!Scenarios}; di; hlt *)
let stopped = Scenarios.stopped

type plan = { slice_name : string; slice : int -> int }

let fixed s = { slice_name = string_of_int s; slice = (fun _ -> s) }

(* [small] clocks within [w] of any of the [around] clocks, else as much as the next window allows *)
let windowed small ~around ~w =
  let slice c =
    if List.exists (fun a -> abs (c - a) <= w) around then small
    else
      let ahead =
        List.fold_left (fun m a -> if a - w > c then min m (a - w - c) else m) 160_000 around
      in
      max 1 ahead
  in
  { slice_name = string_of_int small; slice }

let clock = Rk86_clock.to_int
let event_cycle e = clock (Events.cycle e)
let line cycle action : Session.line = { cycle = Rk86_clock.of_int cycle; action }

let marker_text = function
  | Events.Action { cycle; marker = Samples.Keys { applied; keys; modifiers } } ->
      Some (Printf.sprintf "%d keys %Lx %x applied %d" (clock cycle) keys modifiers (clock applied))
  | Action { cycle; marker = Reset } -> Some (Printf.sprintf "%d reset" (clock cycle))
  | Action { cycle; marker = Load_start _ } -> Some (Printf.sprintf "%d load start" (clock cycle))
  | Action { cycle; marker = Load_done _ } -> Some (Printf.sprintf "%d load done" (clock cycle))
  | _ -> None

let event_text e = match marker_text e with Some s -> Some s | None -> Events.to_text e

module Make (E : Rk86_engine.Engine.S) = struct
  module H = Harness.Make (E)
  module L = H.L

  let fail fmt = Printf.ksprintf failwith fmt
  let check what ok = if not ok then fail "%s" what

  (* to exactly clock [until], or until [pred] *)
  let drive ?(limit = 80_000_000) ?until h plan pred =
    let bound = H.cycle h + limit in
    let finished () =
      let p = pred h in
      match until with Some c -> H.cycle h >= c | None -> p
    in
    while not (finished ()) do
      if H.cycle h >= bound then
        fail "no result by clock %d (%s; %s)" bound (H.phase h)
          (String.concat "; " (List.map Inject.note_to_string (H.notes h)));
      let s = plan.slice (H.cycle h) in
      let s = match until with Some c -> min s (c - H.cycle h) | None -> s in
      ignore (H.advance ~slice:s h)
    done

  let at h c r = H.script h ~at:c r
  let text_at h c s = List.iter (fun k -> at h c (Tap k)) (Harness.text s)

  (* the live run's events, against those of a replay of its log *)
  let replays ?(watch = Rk86_observe.Observe.Watch.monitor) ~tier h =
    let l = H.loop h in
    let session = L.session l in
    match Bundle.make session ~images:(L.images l) with
    | Error m -> fail "bundle: %s" m
    | Ok bundle ->
        let image = Bundle.resolve bundle ~sha256:session.header.image in
        let d =
          Decode.create ~image ~resolve:(Bundle.resolve bundle) (Samples.header ~tier ~watch)
        in
        let events = ref [] in
        (match
           Rk86_engine.Replay.run
             (module E)
             ~tier ~watch ~slice:50_000 bundle
             ~on_batch:(fun data ->
               match Decode.batch d data with
               | Ok o -> events := List.rev_append o.events !events
               | Error m -> fail "replay decode: %s" m)
         with
        | Ok _ -> ()
        | Error m -> fail "replay: %s" m);
        let end_ = H.cycle h in
        let upto l = List.filter (fun e -> event_cycle e < end_) l in
        let text l = List.filter_map event_text (upto l) in
        check "the replay gives the live run's events" (text (List.rev !events) = text (H.events h))

  let summary h =
    let l = H.loop h in
    String.concat "\n" (Session.print (L.session l) :: List.map Inject.note_to_string (H.notes h))

  (* [run plan end_] builds and drives the machine; the reference run (160,000) ends where [until] says,
     the others end at the same clock *)
  let scenario ?(tier = Samples.Console) ?(extra = []) ?watch ?config ?image ~name ~setup ~until
      ~verify () =
    let run plan ~end_ =
      let h = H.create ~tier ?watch ?config ?image () in
      setup h;
      (match end_ with None -> drive h plan until | Some c -> drive ~until:c h plan until);
      h
    in
    let base = run (fixed 160_000) ~end_:None in
    let end_ = H.cycle base in
    let reference = summary base in
    verify base;
    replays ?watch ~tier base;
    let around =
      List.map (fun (l : Session.line) -> clock l.cycle) (H.actions base)
      @ List.map (fun (n : Inject.note) -> clock n.cycle) (H.notes base)
      @ extra
    in
    List.iter
      (fun plan ->
        let h = run plan ~end_:(Some end_) in
        if summary h <> reference then
          fail "%s: the log at slice %s differs from the log at 160,000:\n%s\n--\n%s" name
            plan.slice_name (summary h) reference;
        verify h)
      [ fixed 997; windowed 1 ~around ~w:300 ];
    Printf.printf "%s: logs identical at slices 1, 997 and 160,000\n%!" name

  (* the clock of the first wait for a key after RESET *)
  let ready =
    lazy
      (let h = H.create ~tier:Console () in
       drive h (fixed 160_000) (fun h -> H.fetches h getc <> []);
       List.hd (H.fetches h getc))

  let n_accepted h = List.length (H.accepted h)
  let idle h = H.phase h = "idle"
  let clear h = Inject.sent (H.inject h) = (0L, 0)
  let notes_of h = String.concat "; " (List.map Inject.note_to_string (H.notes h))

  let key_lines h =
    List.filter_map
      (function
        | { Session.cycle; action = Keys { keys; modifiers } } -> Some (clock cycle, keys, modifiers)
        | _ -> None)
      (H.actions h)

  let markers h = List.filter_map marker_text (H.events h)

  (* the batches the reference run made around each press and release are all the injector's own *)
  let repeated () =
    scenario ~name:"two repeated keys"
      ~setup:(fun h -> text_at h 0 "AA")
      ~until:(fun h -> n_accepted h = 2 && idle h)
      ~verify:(fun h ->
        check "two keys taken" (n_accepted h = 2);
        check "no timeout" (H.timeouts h = []);
        check "a press and a release each" (List.length (key_lines h) = 4);
        check "the matrix is clear" (clear h))
      ()

  let ruslat () =
    scenario ~name:"a RUS/LAT tap"
      ~setup:(fun h -> at h 0 (Tap (key "ruslat")))
      ~until:(fun h -> n_accepted h = 1 && idle h)
      ~verify:(fun h ->
        check "taken by process_ruslat"
          (List.map (fun (_, _, by) -> by) (H.accepted h) = [ Harness.ruslat_at ]);
        check "no timeout" (H.timeouts h = []);
        check "the matrix is clear" (clear h))
      ()

  (* A is typed and its deadline falls between the store of its code and its take; F4 is asked for while it
     is down *)
  let drain () =
    let press, store, take =
      let h = H.create ~tier:Full () in
      text_at h 0 "A";
      drive h (fixed 160_000) (fun h -> n_accepted h = 1);
      let take = List.hd (H.fetches h taken) in
      let store =
        List.fold_left
          (fun m e ->
            match e with
            | Events.Bus
                (Commit { write = Some true; addr = Some 0x7609; data = Some 0x41; cycle; _ })
              when clock cycle < take ->
                clock cycle
            | _ -> m)
          0 (H.events h)
      in
      (List.hd (H.presses h), store, take)
    in
    check "a window between the store and the take" (store > press && store < take);
    let short = { Inject.default with mon = ((store + take) / 2) - press } in
    let configured = ref false in
    scenario ~name:"a timeout, a late acceptance and a pending F4"
      ~extra:[ press + 2; take; press + short.mon ]
      ~setup:(fun h ->
        configured := false;
        H.configure h short;
        text_at h 0 "A";
        at h (press + 2) (Tap (key "f4")))
      ~until:(fun h ->
        if (not !configured) && H.timeouts h <> [] then begin
          H.configure h Inject.default;
          configured := true
        end;
        n_accepted h >= 1 && idle h && List.length (H.taken_bytes h) = 2)
      ~verify:(fun h ->
        let kinds =
          List.map
            (fun (n : Inject.note) ->
              match n.what with
              | Accepted _ -> "accepted"
              | Late _ -> "late"
              | Timeout _ -> "timeout"
              | Stalled _ -> "stalled"
              | _ -> "other")
            (H.notes h)
        in
        check ("timeout, late, accepted: " ^ notes_of h) (kinds = [ "timeout"; "late"; "accepted" ]);
        let late =
          List.find_map
            (fun (n : Inject.note) ->
              match n.what with Late _ -> Some (clock n.cycle) | _ -> None)
            (H.notes h)
        in
        check "F4 goes down after the late acceptance"
          (List.nth (H.presses h) (List.length (H.presses h) - 1) > Option.get late);
        check "the matrix is clear" (clear h))
      ()

  (* the keys that are down when RESET is asserted are up at that clock, in the stream and in the log *)
  let held_over ~name ~action ~tail =
    let r = Lazy.force ready in
    let c = r + 200_000 in
    scenario ~name ~extra:[ c ]
      ~setup:(fun h ->
        text_at h 0 "AB";
        at h c action)
      ~until:(fun h -> H.cycle h >= c + tail)
      ~verify:(fun h ->
        check "A went down before" (List.exists (fun (cy, k, _) -> cy < c && k <> 0L) (key_lines h));
        check "the clear is not logged" (List.for_all (fun (cy, _, _) -> cy <> c) (key_lines h));
        check "the keyboard is zeroed at the assertion clock"
          (List.exists
             (fun e ->
               match e with
               | Events.Action { cycle; marker = Keys { keys = 0L; modifiers = 0; _ } } ->
                   clock cycle = c
               | _ -> false)
             (H.events h));
        check "nothing is queued" (Inject.queued (H.inject h) = 0);
        check "the matrix is clear" (clear h))
      ()

  let reset_held () =
    held_over ~name:"a console reset with a key held" ~action:Inject.Reset ~tail:50_000

  let load_held () =
    held_over ~name:"a load with a key held"
      ~action:(Inject.Load { sha256 = Fixture.program_sha; entry = 0 })
      ~tail:(Session.load_clocks + Session.reset_clocks + 50_000)

  (* the press is decided on the clock after the guest polls: a reset asked for then wins *)
  let key_and_reset () =
    let b = Lazy.force ready + 1 in
    scenario ~name:"a key and a reset at one boundary" ~extra:[ b ]
      ~setup:(fun h ->
        text_at h 0 "A";
        at h b Reset)
      ~until:(fun h -> H.cycle h >= b + 20_000)
      ~verify:(fun h ->
        check "no key line at the boundary" (List.for_all (fun (c, _, _) -> c <> b) (key_lines h));
        check "the reset is logged there"
          (List.exists
             (fun (l : Session.line) -> clock l.cycle = b && l.action = Reset)
             (H.actions h));
        check "the pins were never down"
          (List.for_all (fun (_, k, m) -> k = 0L && m = 0) (key_lines h));
        check "the dropped key is reported"
          (List.exists
             (fun (n : Inject.note) ->
               match n.what with Dropped { key = "A"; _ } -> true | _ -> false)
             (H.notes h));
        check "the matrix is clear" (clear h))
      ()

  (* during a load window: a monitor key waits for the monitor, a second load is refused *)
  let split_load () =
    let c = 200_000 in
    let release = c + Session.load_clocks + Session.reset_clocks in
    scenario ~name:"inputs during a split load" ~extra:[ c; release ]
      ~setup:(fun h ->
        at h c (Load { sha256 = Fixture.program_sha; entry = 0 });
        at h (c + 5_000) (Tap (key "A"));
        at h (c + 7_000) (Load { sha256 = Fixture.program_sha; entry = 0 });
        at h (c + 9_000) (Tap (key "B")))
      ~until:(fun h -> n_accepted h = 2 && idle h)
      ~verify:(fun h ->
        check "the second load is refused"
          (List.exists
             (fun (n : Inject.note) -> match n.what with Refused _ -> true | _ -> false)
             (H.notes h));
        check "one load in the log"
          (List.length
             (List.filter
                (fun (l : Session.line) -> match l.action with Load _ -> true | _ -> false)
                (H.actions h))
          = 1);
        check "the release and Load_done are where the schedule puts them"
          (List.mem (Printf.sprintf "%d load done" release) (markers h));
        check "both keys were typed after the window"
          (List.for_all (fun (cy, _, _) -> cy > release) (key_lines h));
        check "the matrix is clear" (clear h))
      ()

  (* a game press in the window is dropped with a note *)
  let split_load_game () =
    let c = 200_000 in
    scenario ~name:"a game press during a split load" ~extra:[ c ]
      ~setup:(fun h ->
        at h c (Load { sha256 = Fixture.program_sha; entry = 0 });
        at h (c + 1_000) (Policy Game);
        at h (c + 5_000) (Press (key "B"));
        at h (c + 7_000) (Load { sha256 = Fixture.program_sha; entry = 0 }))
      ~until:(fun h -> H.cycle h >= c + Session.load_clocks + Session.reset_clocks + 20_000)
      ~verify:(fun h ->
        check "the press is dropped"
          (List.exists
             (fun (n : Inject.note) ->
               match n.what with Dropped { key = "B"; _ } -> true | _ -> false)
             (H.notes h));
        check "the second load is refused"
          (List.exists
             (fun (n : Inject.note) -> match n.what with Refused _ -> true | _ -> false)
             (H.notes h));
        check "no key was applied" (key_lines h = []))
      ()

  (* the schedule of a load (design 7.4): batch boundaries forced at the clocks that matter *)
  let load_schedule () =
    let image = String.init Session.load_clocks (fun i -> Char.chr (i * 7 land 0xff lor 1)) in
    let image = Bytes.of_string image in
    Bytes.set image 0 '\x11';
    Bytes.set image (Session.load_clocks - 1) '\x22';
    let image = Fixture.register (Bytes.to_string image) in
    let sha256 = Session.digest image in
    let c = 100_000 in
    let n = Session.load_clocks and r = Session.reset_clocks in
    let release = c + n + r in
    let boundaries = [ c; c + 1; c + n - 1; c + n; release - 1 ] in
    scenario ~name:"the load schedule" ~extra:boundaries
      ~setup:(fun h ->
        List.iter
          (fun b -> L.script (H.loop h) ~at:(Rk86_clock.of_int b) (Action (Checkpoint "boundary")))
          boundaries;
        at h c (Load { sha256; entry = 0 }))
      ~until:(fun h -> H.cycle h >= release + 100)
      ~verify:(fun h ->
        let ms = markers h in
        check "RESET falls at the release clock"
          (List.exists
             (function Events.Reset_release { cycle } -> clock cycle = release | _ -> false)
             (H.events h));
        check "Load_done is stamped there" (List.mem (Printf.sprintf "%d load done" release) ms);
        check "the load starts at its clock" (List.mem (Printf.sprintf "%d load start" c) ms);
        (match L.ram (H.loop h) with
        | Some ram ->
            check "the first byte" (ram 0 = 0x11);
            check "the last byte" (ram (n - 1) = 0x22)
        | None -> ());
        let parse lines =
          Session.parse
            (Session.print
               {
                 Session.header =
                   { image = Session.digest ""; rom = Session.rom_identity; policy = "monitor" };
                 lines =
                   (line c (Load { sha256; entry = 0 }) :: lines) @ [ line (release + 10) Stop ];
               })
        in
        let keys = Session.Keys { keys = 1L; modifiers = 0 } in
        check "a keys line at the release is rejected"
          (Result.is_error (parse [ line release keys ]));
        check "one a clock later is accepted" (Result.is_ok (parse [ line (release + 1) keys ]));
        check "one in the window is rejected" (Result.is_error (parse [ line (c + 5) keys ])))
      ()

  (* F4 and a game-policy press asked for between two guest events, in the middle of a slice *)
  let mid_slice_f4 () =
    let started =
      let h = H.create ~tier:Console () in
      text_at h 0 "D0,FFF\n";
      drive h (fixed 160_000) (fun h -> n_accepted h = 7);
      match List.rev (H.accepted h) with (c, _, _) :: _ -> c | [] -> assert false
    in
    let c = started + 300_007 in
    scenario ~name:"an F4 asked for in the middle of a slice" ~extra:[ c ]
      ~setup:(fun h ->
        text_at h 0 "D0,FFF\n";
        at h c (Tap (key "f4")))
      ~until:(fun h -> n_accepted h = 8 && idle h)
      ~verify:(fun h ->
        check "F4 goes down exactly there"
          (List.exists (fun (cy, k, _) -> cy = c && k <> 0L) (key_lines h));
        check "released by the check of F4"
          (match List.rev (H.accepted h) with (_, _, by) :: _ -> by = Harness.f4_at | [] -> false);
        check "the matrix is clear" (clear h))
      ()

  let mid_slice_game () =
    let r = Lazy.force ready in
    let down = r + 123_457 and up = r + 223_459 in
    scenario ~name:"a game press asked for in the middle of a slice" ~extra:[ down; up ]
      ~setup:(fun h ->
        at h (r - 1) (Policy Game);
        at h down (Press (key "f4"));
        at h up (Release (key "f4")))
      ~until:(fun h -> H.cycle h >= up + 100_000)
      ~verify:(fun h ->
        check "down exactly there"
          (List.exists (fun (cy, k, _) -> cy = down && k <> 0L) (key_lines h));
        check "up after the first read"
          (List.exists (fun (cy, k, _) -> cy >= up && k = 0L) (key_lines h)))
      ()

  (* the guest has gone: the expiry of a key at the head of the queue is the injector's own step *)
  let empty_batch () =
    let config = { Inject.default with admit = ms 5 } in
    let launched =
      let h = H.create ~tier:Console ~image:stopped () in
      text_at h 0 "G\n";
      drive h (fixed 160_000) (fun h -> n_accepted h = 2);
      H.cycle h
    in
    let c = launched + 50_000 in
    let deadline = c + config.admit in
    let configured = ref false in
    scenario ~image:stopped ~name:"a deadline reached through an empty batch" ~extra:[ c; deadline ]
      ~setup:(fun h ->
        configured := false;
        text_at h 0 "G\n";
        at h c (Tap (key "A")))
      ~until:(fun h ->
        if (not !configured) && n_accepted h >= 2 then begin
          H.configure h config;
          configured := true
        end;
        H.cycle h >= deadline + 1_000)
      ~verify:(fun h ->
        let dropped =
          List.filter_map
            (fun (n : Inject.note) ->
              match n.what with Dropped { key = "A"; _ } -> Some (clock n.cycle) | _ -> None)
            (H.notes h)
        in
        check "dropped at the deadline, to the clock" (dropped = [ deadline ]);
        check "never pressed" (clear h))
      ()

  (* a deadline, a request and a watched fetch at one boundary: the fetch first, then the deadline, then the
     request *)
  let three_way () =
    let press, take =
      let h = H.create ~tier:Console () in
      text_at h 0 "A";
      drive h (fixed 160_000) (fun h -> n_accepted h = 1);
      (List.hd (H.presses h), List.hd (H.fetches h taken))
    in
    let b = take + 1 in
    let tie = { Inject.default with mon = b - press } in
    let configured = ref false in
    scenario ~name:"a deadline, a request and a fetch on the last clock" ~extra:[ b; take ]
      ~setup:(fun h ->
        configured := false;
        H.configure h tie;
        text_at h 0 "A";
        at h b (Tap (key "f4")))
      ~until:(fun h ->
        if (not !configured) && n_accepted h >= 1 then begin
          H.configure h Inject.default;
          configured := true
        end;
        n_accepted h >= 2 && idle h)
      ~verify:(fun h ->
        check ("A was taken, not timed out: " ^ notes_of h) (H.timeouts h = []);
        check "the deadline fell on the boundary of the take" (press + tie.mon = b);
        check "A released at the boundary"
          (List.exists (fun (cy, k, _) -> cy = b && k = 0L) (key_lines h));
        check "the matrix is clear" (clear h))
      ()

  let marker_shown h =
    match L.ram (H.loop h) with
    | Some ram ->
        String.init (String.length Fixture.marker) (fun k ->
            Char.chr (ram (Fixture.marker_addr + k)))
        = Fixture.marker
    | None -> true

  (* the three launch keys are taken, which selects the game policy, and the program has had time to run *)
  let launched h =
    n_accepted h = 3
    && Inject.policy (H.inject h) = Game
    && match List.rev (H.accepted h) with (c, _, _) :: _ -> H.cycle h >= c + 200_000 | [] -> false

  let loads h =
    List.filter
      (fun (l : Session.line) -> match l.action with Load _ -> true | _ -> false)
      (H.actions h)

  (* a tape as the machine's initial image (rk86_console --load): the keys that start it are the only
     lines, and a replay needs the header's image and those lines alone *)
  let startup_tape () =
    let image = Fixture.tape_image in
    scenario ~image ~name:"a tape as the initial image"
      ~setup:(fun h -> at h 0 (Start (Inject.launch_keys 0)))
      ~until:launched
      ~verify:(fun h ->
        let s = L.session (H.loop h) in
        check "the header names the image" (s.header.image = Session.digest image);
        check "no load line" (loads h = []);
        check "a press and a release for each of G, 0 and Enter" (List.length (key_lines h) = 6);
        check "the program ran" (marker_shown h);
        check "the launch ended in the game policy" (Inject.policy (H.inject h) = Game);
        check "the image is in the bundle" (List.mem image (L.images (H.loop h))))
      ()

  (* the same tape loaded into the running machine (Ctrl-] l): a timed load, then the launch keys *)
  let session_tape () =
    let image = Fixture.tape_image in
    let c = Lazy.force ready + 150_000 in
    let release = c + Session.load_clocks + Session.reset_clocks in
    scenario ~name:"a tape loaded in the session" ~extra:[ c; release ]
      ~setup:(fun h ->
        at h c (Load { sha256 = Session.digest image; entry = 0 });
        at h c (Launch (Inject.launch_keys 0)))
      ~until:launched
      ~verify:(fun h ->
        check "one load, at its clock"
          (List.map (fun (l : Session.line) -> clock l.cycle) (loads h) = [ c ]);
        check "Load_done is at the release"
          (List.mem (Printf.sprintf "%d load done" release) (markers h));
        check "the launch keys follow the release"
          (List.length (key_lines h) = 6
          && List.for_all (fun (cy, _, _) -> cy > release) (key_lines h));
        check "the program ran" (marker_shown h);
        check "the launch ended in the game policy" (Inject.policy (H.inject h) = Game);
        check "the image is in the bundle" (List.mem image (L.images (H.loop h))))
      ()

  (* the logs and the hand-written ones the parser must reject *)
  let hand_written () =
    let header =
      { Session.image = Session.digest ""; rom = Session.rom_identity; policy = "monitor" }
    in
    let parse lines = Session.parse (Session.print { Session.header; lines }) in
    let keys = Session.Keys { keys = 1L; modifiers = 0 } in
    let sha = Fixture.program_sha in
    let load = Session.Load { sha256 = sha; entry = 0 } in
    let stop c = line c Stop in
    check "a keys line inside a RESET window is rejected"
      (Result.is_error (parse [ line 100 Reset; line 102 keys; stop 500 ]));
    check "a second load inside the window is rejected"
      (Result.is_error (parse [ line 100 load; line 200 load; stop 90_000 ]));
    check "a key after the window is accepted"
      (Result.is_ok (parse [ line 100 Reset; line 105 keys; stop 500 ]));
    print_endline "hand-written logs: the windows are enforced"

  (* mvi a,a4; sta 8003; lda a000; jmp 0002: an 8255 mode 1 word and a read of the ROM disk, over and
     over *)
  let unmodelled () =
    let image =
      Fixture.register
        (Scenarios.guest [ 0x3e; 0xa4; 0x32; 0x03; 0x80; 0x3a; 0x00; 0xa0; 0xc3; 0x02; 0x00 ])
    in
    let notes tier =
      let h = H.create ~tier ~image () in
      let run () =
        let accepted = n_accepted h + 2 in
        H.type_text h "G\n";
        H.run_until h (fun h -> n_accepted h >= accepted);
        H.run_for h 300_000
      in
      H.run_until h (fun h -> H.fetches h getc <> []);
      run ();
      H.request h Reset;
      let fetched = List.length (H.fetches h getc) in
      H.run_until h (fun h -> List.length (H.fetches h getc) > fetched);
      run ();
      List.filter_map
        (fun (n : Inject.note) ->
          match n.what with
          | Accepted _ -> None
          | _ ->
              let s = Inject.note_to_string n in
              Some
                (String.sub s (String.index s ' ' + 1) (String.length s - String.index s ' ' - 1)))
        (H.notes h)
    in
    let console = notes Console in
    check "the tiers differ" (notes Full = console);
    List.iter print_endline console

  let fast =
    [
      ("hand-written logs", hand_written);
      ("the load schedule", load_schedule);
      ("a game press during a split load", split_load_game);
      ("notes of unmodelled hardware", unmodelled);
    ]

  let all =
    fast
    @ [
        ("two repeated keys", repeated);
        ("a RUS/LAT tap", ruslat);
        ("a timeout, a late acceptance and a pending F4", drain);
        ("a console reset with a key held", reset_held);
        ("a load with a key held", load_held);
        ("a key and a reset at one boundary", key_and_reset);
        ("inputs during a split load", split_load);
        ("an F4 asked for in the middle of a slice", mid_slice_f4);
        ("a game press asked for in the middle of a slice", mid_slice_game);
        ("a deadline reached through an empty batch", empty_batch);
        ("a deadline, a request and a fetch on the last clock", three_way);
        ("a tape as the initial image", startup_tape);
        ("a tape loaded in the session", session_tape);
      ]
end
