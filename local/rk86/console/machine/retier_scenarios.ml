(* The switch of the engine's tier under a running loop (design 5.5): the loop that was switched against
   one that ran in the new tier from the start, at matched clocks. Each scenario fails with a message and
   prints one line when it holds, so the same text serves every engine. *)
module Clock = Rk86_clock
module Samples = Rk86_observe.Samples
module Session = Rk86_engine.Session
module Stop = Rk86_engine.Stop
module Decode = Rk86_engine.Decode
module Fixture = Rk86_engine_fixture.Fixture
module Web_keys = Rk86_web_core.Web_keys
open Rk86_console_lib

let clock = Clock.to_int
let key = Inject.key
let fail fmt = Printf.ksprintf failwith fmt
let check what ok = if not ok then fail "%s" what

type fault = No_fault | Fail_create | Fail_after of int

(* an engine that fails as the next one made is told to *)
module Flaky (E : Rk86_engine.Engine.S) = struct
  type t = { e : E.t; fault : fault }

  let next = ref No_fault

  let create ~tier ?watch ?images ~image () =
    let fault = !next in
    next := No_fault;
    if fault = Fail_create then failwith "injected: create";
    { e = E.create ~tier ?watch ?images ~image (); fault }

  let header t = E.header t.e
  let header_bytes t = E.header_bytes t.e
  let apply t a = E.apply t.e a

  let run t ~clocks ?stop () =
    (match t.fault with
    | Fail_after c when Clock.O.(E.cycle t.e >= Clock.of_int c) -> failwith "injected: run"
    | _ -> ());
    E.run t.e ~clocks ?stop ()

  let hits t = E.hits t.e
  let set_break t addr on = E.set_break t.e addr on
  let cycle t = E.cycle t.e
  let ram t = E.ram t.e
  let rom t = E.rom t.e
  let shadowed t = E.shadowed t.e
  let close t = E.close t.e
end

module Make (E : Rk86_engine.Engine.S) = struct
  module F = Flaky (E)
  module H = Harness.Make (F)
  module L = H.L

  let summary h =
    let l = H.loop h in
    String.concat "\n" (Session.print (L.session l) :: List.map Inject.note_to_string (H.notes h))

  let events_after h mark =
    List.filter_map Loop_scenarios.event_text (List.filteri (fun i _ -> i >= mark) (H.events h))

  let mark h = List.length (H.events h)

  (* to exactly clock [c] *)
  let drive_to h c =
    while H.cycle h < c do
      ignore (H.advance ~slice:(min 160_000 (c - H.cycle h)) h)
    done

  let refused f = match f () with _ -> false | exception Invalid_argument _ -> true

  (* the steps of a retier, a request made before each, to its end, or to the step that cancels it *)
  let replay ?(slice = 10_000) ?(during = []) ?(spread = true) ?(each = fun (_ : int) -> ())
      ?(fault = No_fault) ?cancel_at h tier =
    let l = H.loop h in
    F.next := fault;
    let r = L.retier_start ~slice l tier in
    check "the loop is frozen" (L.frozen l);
    check "a second retier is refused" (refused (fun () -> L.retier_start l tier));
    check "a round is refused" (refused (fun () -> L.round l));
    let pending = ref during in
    if not spread then begin
      List.iter (L.request l) during;
      pending := []
    end;
    let rec go n =
      each n;
      (match !pending with
      | q :: rest ->
          L.request l q;
          pending := rest
      | [] -> ());
      if Some n = cancel_at then begin
        L.retier_cancel r;
        `Cancelled
      end
      else
        match L.retier_step r with
        | `Progress p ->
            check "the progress is a share" (p >= 0. && p <= 1.);
            go (n + 1)
        | `Done -> `Done (n + 1)
        | `Failed m -> `Failed m
    in
    let outcome = go 0 in
    check "the loop is thawed" (not (L.frozen l));
    check "the steps are over" (refused (fun () -> L.retier_step r));
    outcome

  let same name live ~mark_live reference ~mark_reference =
    let a = summary live and b = summary reference in
    if a <> b then fail "%s: the log and the notes differ:\n%s\n--\n%s" name a b;
    let ea = events_after live mark_live and eb = events_after reference mark_reference in
    if ea <> eb then
      fail "%s: the events after the switch differ (%d and %d of them)" name (List.length ea)
        (List.length eb);
    check (name ^ ": the screens differ") (L.cells (H.loop live) = L.cells (H.loop reference));
    check
      (name ^ ": the registers at the last fetch differ")
      (Decode.snapshot (L.decoder (H.loop live)) = Decode.snapshot (L.decoder (H.loop reference)))

  (* [setup] scripts what both runs do; [during] is asked for while the switch replays, and the
     reference has it at [c] *)
  let swap ~name ?(slice = 10_000) ~from_ ~to_ ~setup ~c ?(during = []) ~until
      ?(after = fun (_ : H.t) -> ()) () =
    let live = H.create ~tier:from_ () in
    setup live;
    drive_to live c;
    let mark_live = mark live in
    (match replay ~slice ~during live to_ with
    | `Done n -> check (name ^ ": a request for each step") (n > List.length during)
    | _ -> fail "%s: the replay did not finish" name);
    check (name ^ ": the clock is where it was") (H.cycle live = c);
    check (name ^ ": the tier") (L.tier (H.loop live) = to_);
    after live;
    drive_to live until;
    let reference = H.create ~tier:to_ () in
    setup reference;
    List.iter (H.script reference ~at:c) during;
    drive_to reference c;
    let mark_reference = mark reference in
    drive_to reference until;
    same name live ~mark_live reference ~mark_reference;
    live

  let both name f =
    f ~from_:Samples.Console ~to_:Samples.Full;
    f ~from_:Samples.Full ~to_:Samples.Console;
    Printf.printf "%s: the same as a run in the new tier, both ways\n%!" name

  (* before the monitor reads anything *)
  let early = 100_000

  let after_press () =
    both "a press across the switch" (fun ~from_ ~to_ ->
        let h =
          swap ~name:"a press" ~from_ ~to_
            ~setup:(fun h ->
              H.script h ~at:1_000 (Inject.Policy Inject.Game);
              H.script h ~at:early (Inject.Press (key "A")))
            ~c:120_000
            ~during:[ Inject.Release (key "A") ]
            ~until:320_000
            ~after:(fun h ->
              check "the press is in the log"
                (List.exists
                   (fun (l : Session.line) ->
                     clock l.cycle = early
                     && match l.action with Keys { keys; _ } -> keys <> 0L | _ -> false)
                   (H.actions h)))
            ()
        in
        ignore h)

  let inside_load () =
    let c0 = 100_000 in
    let release = c0 + Session.load_clocks + Session.reset_clocks in
    both "a switch inside a load" (fun ~from_ ~to_ ->
        let h =
          swap ~name:"a load" ~from_ ~to_
            ~setup:(fun h ->
              H.script h ~at:c0 (Inject.Load { sha256 = Fixture.program_sha; entry = 0 }))
            ~c:(c0 + 10_000)
            ~during:[ Inject.Tap (key "A") ]
            ~until:(release + 30_000) ()
        in
        check "the load is done"
          (List.mem
             (Printf.sprintf "%d load done" release)
             (List.filter_map Loop_scenarios.marker_text (H.events h))))

  (* the loop goes on in its tier after a cancel, as after a failure, and what was asked meanwhile is
     delivered at the clock of the switch *)
  let resumed name ~from_ ~setup ~c ~during ~until ~outcome ?(verify = fun (_ : H.t) -> ()) () =
    let live = H.create ~tier:from_ () in
    setup live;
    drive_to live c;
    let mark_live = mark live in
    outcome live during;
    check (name ^ ": the clock is where it was") (H.cycle live = c);
    check (name ^ ": the tier is the old one") (L.tier (H.loop live) = from_);
    verify live;
    drive_to live until;
    let reference = H.create ~tier:from_ () in
    setup reference;
    List.iter (H.script reference ~at:c) during;
    drive_to reference c;
    let mark_reference = mark reference in
    drive_to reference until;
    same name live ~mark_live reference ~mark_reference

  let early_setup h =
    H.script h ~at:1_000 (Inject.Policy Inject.Game);
    H.script h ~at:early (Inject.Press (key "A"))

  let early_during = [ Inject.Release (key "A"); Inject.Tap (key "B") ]

  let cancelled h during =
    match replay ~slice:10_000 ~during ~spread:false h Samples.Full ~cancel_at:3 with
    | `Cancelled -> ()
    | _ -> fail "the replay ended before the cancel"

  let failed fault h during =
    match replay ~slice:10_000 ~during ~spread:false ~fault h Samples.Full with
    | `Failed m -> check "the failure is reported" (String.length m > 0)
    | _ -> fail "the replay did not fail"

  let cancel () =
    resumed "a cancel" ~from_:Samples.Console ~setup:early_setup ~c:120_000 ~during:early_during
      ~until:320_000 ~outcome:cancelled ();
    print_endline "a cancelled switch: the loop goes on in its tier, with what was asked meanwhile"

  let failure () =
    List.iter
      (fun (name, fault) ->
        resumed name ~from_:Samples.Console ~setup:early_setup ~c:120_000 ~during:early_during
          ~until:320_000 ~outcome:(failed fault) ())
      [ ("a failure in the replay", Fail_after 50_000); ("a failure to start", Fail_create) ];
    print_endline "a failed switch: the loop goes on in its tier, with what was asked meanwhile"

  (* the Break hits of the rounds up to clock [c], and the fetch each saw, which the full tier gives *)
  let break_rounds h c =
    let l = H.loop h in
    let pcs = ref [] in
    while H.cycle h < c do
      L.also l (Stop.of_list [ Stop.Break ]);
      let b = L.round ~limit:(c - H.cycle h) l in
      if Stop.mem b.hits Stop.Break then
        pcs :=
          Option.map (fun (s : Decode.snapshot) -> s.pc) (Decode.snapshot (L.decoder l)) :: !pcs
    done;
    List.rev !pcs

  (* a breakpoint kept, removed and added while the switch replays; a RESET after it runs the boot again
     past the same fetch *)
  let breaks () =
    let fetches = Fixture.fetches (Stop_scenarios.probe (module E) 60_000) in
    let f = Stop_scenarios.unique fetches in
    let c = clock f.accepted + 2_000 in
    let case name ~before ~during ~expect ~hits =
      let h = H.create ~tier:Samples.Console () in
      let l = H.loop h in
      L.set_breaks l before;
      let seen = break_rounds h c in
      check (name ^ ": the first boot") (seen = if before = [] then [] else [ None ]);
      (match
         replay ~slice:1_000 ~each:(fun n -> if n = 1 then L.set_breaks l during) h Samples.Full
       with
      | `Done _ -> ()
      | _ -> fail "%s: the replay did not finish" name);
      check (name ^ ": the break set") (L.breaks l = expect);
      L.request l Inject.Reset;
      L.boundary l;
      let after = break_rounds h (c + 150_000) in
      check (name ^ ": the breaks after the reset") (after = hits)
    in
    case "kept" ~before:[ f.addr ] ~during:[ f.addr ] ~expect:[ f.addr ] ~hits:[ Some f.addr ];
    case "removed" ~before:[ f.addr ] ~during:[] ~expect:[] ~hits:[];
    case "added" ~before:[] ~during:[ f.addr ] ~expect:[ f.addr ] ~hits:[ Some f.addr ];
    print_endline "breakpoints: kept, removed and added across the switch"

  (* the bytes of both views are the same after the switch, and after it still those of a run in the new
     tier *)
  let mem () =
    let ranges = [ (0, 0x20); (0x7600, 0x100); (0x7ff0, 0x20); (0xf000, 0x40); (0xf7f0, 0x20) ] in
    let ranges = ranges @ [ (0xf800, 0x20); (0xfff0, 0x10); (0x8000, 4) ] in
    let read h =
      List.concat_map
        (fun view -> List.map (fun (addr, len) -> L.mem (H.loop h) view ~addr ~len) ranges)
        [ Loop.Physical; Loop.Cpu ]
    in
    let fetches = Fixture.fetches (Stop_scenarios.probe (module E) 60_000) in
    let c = clock (List.nth fetches 3).accepted + 100 in
    let live = H.create ~tier:Samples.Console () in
    drive_to live c;
    let before = read live in
    (match replay live Samples.Full with `Done _ -> () | _ -> fail "the replay did not finish");
    check "the same bytes after the switch" (read live = before);
    drive_to live (c + 20_000);
    let reference = H.create ~tier:Samples.Full () in
    drive_to reference (c + 20_000);
    check "the bytes of a run in the new tier" (read live = read reference);
    print_endline "memory: both views read the replacement engine"

  (* the clock of the first wait for a key after RESET *)
  let ready =
    lazy
      (let h = H.create ~tier:Samples.Console () in
       H.run_until h (fun h -> H.fetches h Harness.getc <> []);
       List.hd (H.fetches h Harness.getc))

  let down web code key =
    match Web_keys.map ~code ~key ~ctrl:false with
    | Some (physical, monitor) -> Web_keys.down web ~code ~physical ~monitor
    | None -> fail "no key at %s" code

  let sent h = Inject.sent (H.inject h)

  let at_clock_zero_keys h c =
    List.exists
      (fun (l : Session.line) ->
        clock l.cycle = c
        && match l.action with Keys { keys = 0L; modifiers = 0 } -> true | _ -> false)
      (H.actions h)

  (* Monitor keys typed before the switch and during it go on to be typed after it *)
  let typing () =
    let r = Lazy.force ready in
    let live =
      swap ~name:"typing" ~from_:Samples.Console ~to_:Samples.Full
        ~setup:(fun h -> H.type_text h "AB")
        ~c:(r - 100_000)
        ~during:[ Inject.Tap (key "C") ]
        ~until:(r + 4_000_000) ()
    in
    check "the three keys are taken" (List.length (H.accepted live) = 3);
    print_endline "typing across the switch: the same as a run in the new tier"

  (* a key the guest has read is released during the replay: at the clock of the switch, in the log and in
     the stream, and the first read after it sees the key up *)
  let game_setup r h =
    H.script h ~at:(r - 1) (Inject.Policy Inject.Game);
    H.script h ~at:(r + 20_000) (Inject.Press (key "A"))

  let release () =
    let r = Lazy.force ready in
    let c = r + 300_000 in
    let during = [ Inject.Release (key "A") ] in
    let verify h = check "the release is at the clock of the switch" (at_clock_zero_keys h c) in
    ignore
      (swap ~name:"a release" ~from_:Samples.Console ~to_:Samples.Full ~setup:(game_setup r) ~c
         ~during ~until:(c + 400_000) ~after:verify ());
    resumed "a release, then a cancel" ~from_:Samples.Console ~setup:(game_setup r) ~c ~during
      ~until:(c + 400_000) ~outcome:cancelled ~verify ();
    resumed "a release, then a failure" ~from_:Samples.Console ~setup:(game_setup r) ~c ~during
      ~until:(c + 400_000) ~outcome:(failed (Fail_after 100_000)) ~verify ();
    print_endline "a release during the replay: at the clock of the switch, whatever its end"

  (* two keys held across the switch, and let go during it: one by its keyup, both by a blur *)
  let letting_go () =
    let r = Lazy.force ready in
    let c = r + 300_000 in
    let web, first = down Web_keys.empty "KeyA" "a" in
    let web, second = down web "KeyB" "b" in
    let setup h =
      H.script h ~at:(r - 1) (Inject.Policy Inject.Game);
      List.iter (H.script h ~at:(r + 20_000)) (first @ second)
    in
    let case name during ~held =
      let h =
        swap ~name ~from_:Samples.Console ~to_:Samples.Full ~setup ~c ~during ~until:(c + 400_000)
          ()
      in
      check (name ^ ": what is left down") (sent h <> (0L, 0) = held)
    in
    case "a keyup" (snd (Web_keys.up web ~code:"KeyA")) ~held:true;
    case "a blur" (snd (Web_keys.blur web)) ~held:false;
    print_endline "keys let go during the replay: applied once after it"

  (* Policy Game, then the key, asked for during the replay: held until its Up *)
  let policy_then_hold () =
    let r = Lazy.force ready in
    let a = key "A" in
    let c = r + 100_000 in
    let live =
      swap ~name:"a policy and a hold" ~from_:Samples.Console ~to_:Samples.Full
        ~setup:(fun _ -> ())
        ~c
        ~during:[ Inject.Policy Inject.Game; Inject.Down { physical = a; monitor = Some a } ]
        ~until:(c + 3_000_000) ()
    in
    check "held past the window of the game policy" (fst (sent live) <> 0L);
    H.request live (Inject.Up a);
    drive_to live (H.cycle live + 400_000);
    check "released by its Up" (sent live = (0L, 0));
    print_endline "a policy and a key queued during the replay: held until Up"

  (* US Shift+2 asked for during the replay, with the policy changed before it, in both directions *)
  let shift_2 () =
    let r = Lazy.force ready in
    let c = r + 100_000 in
    let web, shift = down Web_keys.empty "ShiftLeft" "Shift" in
    let web, two = down web "Digit2" "@" in
    let game =
      swap ~name:"Shift+2 into the game" ~from_:Samples.Console ~to_:Samples.Full
        ~setup:(fun _ -> ())
        ~c
        ~during:((Inject.Policy Inject.Game :: shift) @ two)
        ~until:(c + 600_000) ()
    in
    let keys, modifiers = sent game in
    check "shift and 2 are down" (keys <> 0L && modifiers <> 0);
    let web, up_shift = Web_keys.up web ~code:"ShiftLeft" in
    List.iter (H.request game) up_shift;
    drive_to game (H.cycle game + 400_000);
    let keys, modifiers = sent game in
    check "shift let go first: only 2 is down" (keys <> 0L && modifiers = 0);
    let _, up_two = Web_keys.up web ~code:"Digit2" in
    List.iter (H.request game) up_two;
    drive_to game (H.cycle game + 400_000);
    check "2 let go" (sent game = (0L, 0));
    let monitor =
      swap ~name:"Shift+2 into the monitor" ~from_:Samples.Console ~to_:Samples.Full
        ~setup:(fun h -> H.script h ~at:(r - 1) (Inject.Policy Inject.Game))
        ~c
        ~during:((Inject.Policy Inject.Monitor :: shift) @ two)
        ~until:(c + 4_000_000) ()
    in
    (match H.accepted monitor with
    | [ _ ] -> ()
    | l -> fail "%d keys taken, not one" (List.length l));
    print_endline "Shift+2 queued during the replay: both policy directions"

  (* what a switch costs: the console tier run for a few seconds of machine time, then replayed in the
     full tier and back, timed, with what that means for a long session *)
  let measure () =
    let machine = 64_000_000 in
    let h = H.create ~tier:Samples.Console () in
    let l = H.loop h in
    L.set_slice l 1_000_000;
    while H.cycle h < machine do
      ignore (L.round ~limit:(machine - H.cycle h) l)
    done;
    List.iter
      (fun (from_, to_, tier) ->
        let start = Unix.gettimeofday () in
        match replay ~slice:1_000_000 h tier with
        | `Done n ->
            let s = Unix.gettimeofday () -. start in
            let rate = float_of_int machine /. s in
            Printf.printf
              "replay %s -> %s: %d clocks in %d steps, %.1f s: %.2f M clocks/s; 5 minutes of \
               machine time would take %.0f minutes, an hour %.1f hours\n\
               %!"
              from_ to_ machine n s (rate /. 1e6)
              (4.8e9 /. rate /. 60.)
              (57.6e9 /. rate /. 3600.)
        | _ -> fail "the replay did not finish")
      [ ("console", "full", Samples.Full); ("full", "console", Samples.Console) ]

  let fast =
    [
      ("memory across a switch", mem);
      ("breakpoints across a switch", breaks);
      ("a switch inside a load", inside_load);
      ("a press across the switch", after_press);
      ("a cancelled switch", cancel);
      ("a failed switch", failure);
    ]

  let slow =
    [
      ("typing across a switch", typing);
      ("a release during the replay", release);
      ("keys let go during the replay", letting_go);
      ("a policy and a hold", policy_then_hold);
      ("Shift+2 during the replay", shift_2);
    ]

  let all = fast @ slow
end
