(* The tests of the monitor policy on the machine (design 7.3, "Tests"). Each scenario fails with a
   message and prints one line when it holds, so the same text serves every engine. *)
module Events = Rk86_observe.Events
module Observe = Rk86_observe.Observe
module Commits = Rk86_observe.Commits
module Analysis = Rk86_observe.Analysis
module Monitor = Rk86_observe.Monitor
module Stop = Rk86_engine.Stop
module Session = Rk86_engine.Session
open Rk86_console_lib

let getc = Harness.getc
let taken = Harness.taken
let ruslat_at = Harness.ruslat_at
let f4_at = Harness.f4_at
let putc = Harness.putc
let label = Harness.label

(* guests of our own, at 0000: the monitor's G starts them *)
let guest bytes = String.concat "" (List.map (fun b -> String.make 1 (Char.chr b)) bytes)

(* mvi a,0; sta 8000; lda 8001; jmp 0: port B read with every line selected *)
let polling = guest [ 0x3e; 0x00; 0x32; 0x00; 0x80; 0x3a; 0x01; 0x80; 0xc3; 0x00; 0x00 ]

(* di; hlt *)
let stopped = guest [ 0xf3; 0x76 ]

module Make (E : Rk86_engine.Engine.S) = struct
  module H = Harness.Make (E)

  let fail fmt = Printf.ksprintf failwith fmt
  let check what ok = if not ok then fail "%s" what
  let wait_ready h = H.run_until h (fun h -> H.fetches h getc <> [])
  let n_accepted h = List.length (H.accepted h)
  let idle h = H.phase h = "idle"
  let last l = List.nth l (List.length l - 1)

  let verdict h what ok =
    if not ok then
      fail "%s (%s; %s)" what
        (String.concat "; " (List.map Inject.note_to_string (H.notes h)))
        (H.phase h)

  let clear h = Inject.sent (H.inject h) = (0L, 0)

  (* the keys the monitor took, in order, with the byte it had in keyboard_repeat *)
  let took h = List.map snd (H.taken_bytes h)

  let typing () =
    let h = H.create () in
    H.type_text h "A\nAA\n";
    H.run_until h (fun h -> List.length (H.lines_typed h) >= 2 && idle h);
    check "the lines typed are A and AA" (H.lines_typed h = [ "A"; "AA" ]);
    check "five keys taken" (n_accepted h = 5);
    check "the bytes the monitor took" (took h = [ 0x41; 0x0d; 0x41; 0x41; 0x0d ]);
    check "no timeout" (H.timeouts h = []);
    check "nothing before the first poll" (List.hd (H.presses h) = List.hd (H.fetches h getc) + 1);
    check "five presses" (List.length (H.presses h) = 5);
    check "the matrix is clear" (clear h);
    print_endline "typing: ok"

  let ruslat () =
    let h = H.create () in
    wait_ready h;
    let r = H.cycle h in
    H.request h (Tap (Inject.key "ruslat"));
    H.run_until h (fun h -> n_accepted h = 1 && idle h);
    let toggles = List.filter (fun c -> c > r) (H.ruslat_changes h) in
    check "one toggle" (List.length toggles = 1);
    check "by process_ruslat" (List.map (fun (_, _, by) -> by) (H.accepted h) = [ ruslat_at ]);
    check "no timeout" (H.timeouts h = []);
    let release =
      List.find
        (fun c -> c > List.hd (H.presses h))
        (List.map (fun (l : Session.line) -> Rk86_clock.to_int l.cycle) (H.actions h))
    in
    check "toggled after the release" (List.hd toggles > release);
    check "the matrix is clear" (clear h);
    print_endline "ruslat: ok"

  let f4_prompt () =
    let h = H.create () in
    wait_ready h;
    H.request h (Tap (Inject.key "f4"));
    H.run_until h (fun h -> n_accepted h = 1 && idle h);
    check "taken at the prompt, as 03" (took h = [ 0x03 ]);
    check "by the take of entry_getc" (List.map (fun (_, _, by) -> by) (H.accepted h) = [ taken ]);
    check "no timeout" (H.timeouts h = []);
    check "the matrix is clear" (clear h);
    print_endline "f4 at the prompt: ok"

  let fst3 (a, _, _) = a
  let by (_, _, b) = b

  (* a dump prints through entry_putc for a long time: the Enter that starts it is taken, and the
     output is under way *)
  let dumping h text =
    H.type_text h text;
    let keys = String.length text in
    H.run_until h (fun h -> n_accepted h = keys);
    let started = fst3 (last (H.accepted h)) in
    H.run_until h (fun h -> List.exists (fun c -> c > started) (H.fetches h putc));
    H.cycle h

  let after c l = List.filter (fun x -> x > c) l

  let during_output () =
    let h = H.create () in
    let r = dumping h "D0,1DF\n" in
    H.request h (Tap (Inject.key "A"));
    H.run_until ~limit:80_000_000 h (fun h -> n_accepted h = 8);
    let press = last (H.presses h) in
    let poll = List.hd (after r (H.fetches h getc)) in
    check "pressed at the first poll after the request" (press = poll + 1);
    check "the output was still going"
      (after r (H.fetches h putc) <> []
      && List.exists (fun c -> c < poll) (after r (H.fetches h putc)));
    check "taken once, as A" (n_accepted h = 8 && last (took h) = 0x41);
    H.type_text h "\n";
    H.run_until h (fun h -> List.length (H.lines_typed h) >= 2 && idle h);
    check "the line editor has A" (last (H.lines_typed h) = "A");
    check "no timeout" (H.timeouts h = []);
    print_endline "key queued during output: ok"

  let f4_dump () =
    let h = H.create () in
    let r = dumping h "D0,FFF\n" in
    let also = Stop.of_list [ Ppi_read ] in
    H.request h (Tap (Inject.key "f4"));
    H.run_until ~also h (fun h -> n_accepted h = 8);
    let press = last (H.presses h) in
    check "pressed before any poll" (List.for_all (fun c -> c > press) (after r (H.fetches h getc)));
    check "in the dump, not at its end" (after press (H.fetches h putc) <> []);
    check "released by the check of F4" (by (last (H.accepted h)) = f4_at);
    let accepted_at = fst3 (last (H.accepted h)) in
    H.run_until h (fun h ->
        List.exists
          (function
            | Analysis.Monitor (Phase { phase = Prompt; cycle }) ->
                Rk86_clock.to_int cycle > accepted_at
            | _ -> false)
          (H.records h)
        && idle h);
    check "the error mark"
      (List.exists
         (function
           | Analysis.Monitor (Refused { cycle }) -> Rk86_clock.to_int cycle > accepted_at
           | _ -> false)
         (H.records h));
    check "no timeout" (H.timeouts h = []);
    check "the matrix is clear" (clear h);
    print_endline "F4 during a dump: ok"

  (* the run to the take of A and the clocks around it: the press, the last store of its code in
     keyboard_repeat, and the take; and where the click of the key ([sound]) is played *)
  type geometry = { press : int; store : int; take : int; click : int option }

  let sound_ret = label "SOUND" + 0x10

  let geometry config =
    let watch = Observe.Watch.monitor @ [ label "SOUND"; sound_ret ] in
    let h = H.create ?config ~watch () in
    wait_ready h;
    H.request h (Tap (Inject.key "A"));
    H.run_until h (fun h -> n_accepted h = 1);
    let press = List.hd (H.presses h) in
    let take = fst (List.hd (H.taken_bytes h)) in
    let stores =
      List.filter_map
        (function
          | Events.Bus
              (Commit { write = Some true; addr = Some 0x7609; data = Some 0x41; cycle; _ })
            when Rk86_clock.to_int cycle < take ->
              Some (Rk86_clock.to_int cycle)
          | _ -> None)
        (H.events h)
    in
    let click = List.find_opt (fun c -> c > press && c < take) (H.fetches h (label "SOUND")) in
    { press; store = last stores; take; click }

  (* A is typed, and F4 is requested in the window between the store of A's code and its take, then
     the same with A's deadline expiring there *)
  let a_then_f4 ~expire () =
    let g = geometry None in
    check "a window" (g.store < g.take);
    let config =
      if expire then Some { Inject.default with mon = ((g.store + g.take) / 2) - g.press } else None
    in
    let h = H.create ?config () in
    wait_ready h;
    H.request h (Tap (Inject.key "A"));
    H.script h ~at:(g.store + 1) (Tap (Inject.key "f4"));
    (* the short deadline is A's; F4 gets the usual one *)
    H.run_until h (fun h -> H.timeouts h <> [] || n_accepted h > 0);
    H.configure h Inject.default;
    H.run_until h (fun h ->
        (n_accepted h >= if expire then 1 else 2) && idle h && List.length (H.taken_bytes h) = 2);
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
    if expire then begin
      check "A times out, completes late, F4 is accepted" (kinds = [ "timeout"; "late"; "accepted" ])
    end
    else check "two separate completions" (kinds = [ "accepted"; "accepted" ]);
    check "41 and then 03" (took h = [ 0x41; 0x03 ]);
    let f4_press = last (H.presses h) in
    check "F4 goes down after A's take" (f4_press > g.take);
    check "the matrix is clear" (clear h);
    print_endline
      (if expire then "A expires before its take, F4 pending: ok" else "F4 after the store of A: ok")

  (* A's deadline falls in the click, T_drain is shorter than it *)
  let a_in_the_click () =
    let g = geometry None in
    let click = Option.get g.click in
    let config = { Inject.default with mon = click + 200 - g.press; drain = Inject.ms 1 } in
    let watch = Observe.Watch.monitor @ [ label "SOUND"; sound_ret ] in
    let h = H.create ~config ~watch () in
    wait_ready h;
    H.request h (Tap (Inject.key "A"));
    H.script h ~at:(g.press + 2) (Tap (Inject.key "f4"));
    H.run_until h (fun h -> H.timeouts h <> []);
    H.configure h Inject.default;
    H.run_until h (fun h -> List.length (H.taken_bytes h) = 2 && idle h);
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
    check "A times out, the drain is reported, A is late, F4 is accepted"
      (kinds = [ "timeout"; "stalled"; "late"; "accepted" ]);
    check "41 and then 03" (took h = [ 0x41; 0x03 ]);
    let late =
      List.find_map
        (fun (n : Inject.note) ->
          match n.what with Late _ -> Some (Rk86_clock.to_int n.cycle) | _ -> None)
        (H.notes h)
    in
    check "F4 goes down after A's late take" (last (H.presses h) > Option.get late);
    print_endline "A expires in the click: ok"

  (* the guest leaves the monitor: nothing is polled, nothing is taken *)
  let guest_gone program name =
    let config = { Inject.default with mon = Inject.ms 100; drain = Inject.ms 5 } in
    let h = H.create ~config ~image:program () in
    H.type_text h "G\n";
    H.run_until h (fun h -> n_accepted h = 2);
    let launched = H.cycle h in
    H.configure h { config with admit = Inject.ms 100 };
    H.request h (Tap (Inject.key "A"));
    H.run_for h (Inject.ms 150);
    verdict h "A was never pressed" (List.length (H.presses h) = 2);
    verdict h "A was dropped"
      (List.exists
         (fun (n : Inject.note) ->
           match n.what with Dropped { key = "A"; _ } -> true | _ -> false)
         (H.notes h));
    H.configure h { config with admit = Inject.ms 100; mon = Inject.ms 20 };
    H.request h (Tap (Inject.key "f4"));
    H.run_for h (Inject.ms 80);
    verdict h "F4 went down and timed out"
      (List.length (H.presses h) = 3
      && List.exists
           (fun (n : Inject.note) ->
             match n.what with Timeout { key = "f4"; wait = Down } -> true | _ -> false)
           (H.notes h));
    verdict h "the drain is reported"
      (List.exists
         (fun (n : Inject.note) -> match n.what with Stalled { key = "f4" } -> true | _ -> false)
         (H.notes h));
    H.request h (Tap (Inject.key "B"));
    H.run_for h (Inject.ms 150);
    verdict h "B was never pressed" (List.length (H.presses h) = 3);
    verdict h "B was dropped"
      (List.exists
         (fun (n : Inject.note) ->
           match n.what with Dropped { key = "B"; _ } -> true | _ -> false)
         (H.notes h));
    verdict h "the matrix is clear" (clear h);
    verdict h "no fetch of the monitor since the launch"
      (after launched (H.fetches h getc) = [] && after launched (H.fetches h taken) = []);
    Printf.printf "%s: ok\n" name

  (* the game policy over a guest that has left the monitor: a key pressed and released at once is
     let go at the first read that shows it, or by the bound when the guest reads nothing *)
  let game_guest program ~reads name =
    let h = H.create ~image:program () in
    H.type_text h "G\n";
    H.run_until h (fun h -> n_accepted h = 2);
    H.request h (Policy Game);
    H.run_for h (Inject.ms 10);
    H.request h (Press (Inject.key "f4"));
    H.request h (Release (Inject.key "f4"));
    H.run_for h (Inject.ms 40);
    let pressed = last (H.presses h) in
    let sees_f4 =
      List.filter_map
        (function
          | Events.Ppi { write = false; port = Some 1; data = Some d; cycle; _ }
            when Rk86_clock.to_int cycle >= pressed && d land 0x40 = 0 ->
              Some (Rk86_clock.to_int cycle)
          | _ -> None)
        (H.events h)
    in
    if reads then begin
      verdict h "released at the first read that shows it" (List.length sees_f4 = 1 && clear h);
      verdict h "no timeout" (H.timeouts h = [])
    end
    else begin
      verdict h "still down for the guest that reads nothing" (sees_f4 = [] && not (clear h));
      H.run_for h Inject.default.fallback;
      verdict h "let go by the bound" (clear h && List.length (H.timeouts h) = 1)
    end;
    Printf.printf "game policy, %s: ok\n" name

  (* the time the monitor takes to print the output of a dump, from the take of its Enter to the
     next wait for a key *)
  let output_time range =
    let text = "D0," ^ range ^ "\n" in
    let h = H.create ~tier:Console () in
    H.type_text h text;
    let keys = String.length text in
    H.run_until ~limit:200_000_000 h (fun h -> n_accepted h = keys);
    let started = fst3 (last (H.accepted h)) in
    H.run_until ~limit:200_000_000 h (fun h -> after started (H.fetches h getc) <> []);
    List.hd (after started (H.fetches h getc)) - started

  let measure () =
    List.iter
      (fun (lines, range) ->
        let c = output_time range in
        Printf.printf "D of %d lines: %d clocks, %d ms\n%!" lines c (c / 16_000))
      [ (1, "F"); (16, "FF"); (30, "1DF"); (64, "3FF") ]

  let all =
    [
      ("typing", typing);
      ("ruslat", ruslat);
      ("f4 at the prompt", f4_prompt);
      ("key during output", during_output);
      ("f4 during a dump", f4_dump);
      ("f4 after the store", a_then_f4 ~expire:false);
      ("a expires before its take", a_then_f4 ~expire:true);
      ("a expires in the click", a_in_the_click);
      ("polling guest", fun () -> guest_gone polling "a guest that polls with all lines selected");
      ("stopped guest", fun () -> guest_gone stopped "a stopped guest");
      ( "game policy, polling guest",
        fun () -> game_guest polling ~reads:true "a guest that polls with all lines selected" );
      ("game policy, stopped guest", fun () -> game_guest stopped ~reads:false "a stopped guest");
    ]
end
