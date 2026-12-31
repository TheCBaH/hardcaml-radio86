(* The game policy of the injector: held inputs, one qualifying read for a release that came early, the
   hold window of legacy input, and the bound for a key the guest never reads. *)
open Unit
open Rk86_console_lib

let hold = Inject.default.hold
let fallback = Inject.default.fallback

(* in the game policy, after RESET *)
let game ?config () =
  let s = start ?config () in
  at s ~events:[ reset 0; release 4 ] 10 ~requests:[ Inject.Policy Game ];
  s

let press name = Inject.Press (key name)
let release_key name = Inject.Release (key name)

(* the all lines selected, the row of [name] low *)
let all_lines cycle name =
  match (key name).key with
  | Rk86.Keyboard.Matrix n -> read cycle ~pa:0 ~data:(0xff lxor (1 lsl (n mod 8)))
  | Modifier _ -> invalid_arg "all_lines"

let%expect_test "held_keys_stay_held" =
  let s = game () in
  at s ~requests:[ press "A" ] 100;
  at s ~requests:[ press "B" ] 200;
  state s;
  at s ~events:[ down 250 (key "A"); down 260 (key "B") ] 300 ~requests:[ release_key "B" ];
  state s;
  at s ~requests:[ release_key "A" ] 400;
  state s;
  [%expect
    {|
    @100 keys A
    @200 keys A+B
      [game, 0 queued, sent A+B, deadline 1600100]
    @300 keys A
      [game, 0 queued, sent A, deadline -]
    @400 keys none
      [game, 0 queued, sent none, deadline -]
    |}]

let%expect_test "a_tap_released_early" =
  let s = game () in
  at s ~requests:[ press "A"; release_key "A" ] 100;
  state s;
  Printf.printf "stop at reads: %b\n" (Rk86_engine.Stop.mem (Inject.stop s.inj) Ppi_read);
  (* a read before the press was applied is not the guest's first sight of it *)
  at s ~events:[ down 90 (key "A") ] 150;
  state s;
  at s ~events:[ down 190 (key "A") ] 191;
  state s;
  Printf.printf "stop at reads: %b\n" (Rk86_engine.Stop.mem (Inject.stop s.inj) Ppi_read);
  [%expect
    {|
    @100 keys A
      [game, 0 queued, sent A, deadline 1600100]
    stop at reads: true
      [game, 0 queued, sent A, deadline 1600100]
    @191 keys none
      [game, 0 queued, sent none, deadline -]
    stop at reads: false
    |}]

let%expect_test "a_kitty_key_is_not_given_a_window" =
  let s = game () in
  at s ~requests:[ press "A" ] 100;
  at s ~events:[ down 150 (key "A") ] 151;
  at s ~events:[ down 1_000_000 (key "A") ] 1_000_001;
  state s;
  [%expect {|
    @100 keys A
      [game, 0 queued, sent A, deadline -]
    |}]

let%expect_test "legacy_input_has_a_window_and_repeat_extends_it" =
  let s = game () in
  at s ~requests:[ tap "A" ] 100;
  at s ~events:[ down 150 (key "A") ] 151;
  state s;
  let first = Option.get (next_deadline s.inj) in
  Printf.printf "the window ends %d clocks after the first read\n" (first - 150);
  (* a repeat of the key before the end *)
  at s ~requests:[ tap "A" ] (first - 1000);
  let second = Option.get (next_deadline s.inj) in
  Printf.printf "extended by %d clocks\n" (second - first);
  at s second;
  state s;
  [%expect
    {|
    @100 keys A
      [game, 0 queued, sent A, deadline 1120150]
    the window ends 1120000 clocks after the first read
    extended by 1119000 clocks
    @2239150 keys none
      [game, 0 queued, sent none, deadline -]
    |}]

let%expect_test "a_key_never_read_is_let_go" =
  let s = game () in
  at s ~requests:[ press "A"; tap "B" ] 100;
  Printf.printf "bound at +%d ms\n" ((Option.get (next_deadline s.inj) - 100) / Inject.ms 1);
  at s (100 + fallback);
  state s;
  (* the release of a key already let go is of no use *)
  at s ~requests:[ release_key "A" ] (200 + fallback);
  state s;
  [%expect
    {|
    @100 keys A+B
    bound at +100 ms
    @1600100 keys none
    @1600100 B not taken in time
    @1600100 A not taken in time
      [game, 0 queued, sent none, deadline -]
      [game, 0 queued, sent none, deadline -]
    |}]

let%expect_test "all_lines_selected_reads_count" =
  let s = game () in
  at s ~requests:[ press "G" ] 100;
  at s ~events:[ all_lines 150 "G" ] 151 ~requests:[ release_key "G" ];
  state s;
  [%expect
    {|
    @100 keys G
    @151 keys none
      [game, 0 queued, sent none, deadline -]
    |}]

let%expect_test "modifiers_are_keys_of_their_own" =
  let s = game () in
  at s ~requests:[ press "shift"; press "A" ] 100;
  at s ~events:[ down 120 (key "A"); read ~port:2 150 ~pa:0 ~data:0xdf ] 151;
  state s;
  (* both have been read, so a release is at once, and the other stays *)
  at s ~requests:[ release_key "A" ] 200;
  state s;
  [%expect
    {|
    @100 keys A+shift
      [game, 0 queued, sent A+shift, deadline -]
    @200 keys shift
      [game, 0 queued, sent shift, deadline -]
    |}]

let%expect_test "reset_and_policy" =
  let s = game () in
  at s ~requests:[ press "A"; press "B" ] 100;
  (* a reset of ours: the keys are dropped, and the monitor has the keys again *)
  at s ~requests:[ Inject.Reset ] 200;
  at s ~requests:[ press "C" ] 201;
  state s;
  (* the game policy asked for in the window: nothing is pressed over it *)
  at s ~requests:[ Inject.Policy Game ] 202;
  at s ~requests:[ press "D" ] 203;
  at s ~events:[ reset 200; release 204 ] 300;
  at s ~requests:[ press "C" ] 301;
  state s;
  at s ~requests:[ Inject.Policy Monitor ] 400;
  state s;
  at s ~requests:[ tap "D" ] 401;
  state s;
  [%expect
    {|
    @100 keys A+B
    @200 reset
    @200 B dropped: reset
    @200 A dropped: reset
      [booting, 1 queued, sent none, deadline 16000204]
    @202 C dropped: the key policy changed
    @203 D dropped: RESET is held
    @301 keys C
      [game, 0 queued, sent C, deadline 1600301]
    @400 keys none
    @400 C dropped: the key policy changed
      [idle, 0 queued, sent none, deadline -]
      [idle, 1 queued, sent none, deadline 80000401]
    |}]

let%expect_test "guest_reset" =
  let s = game () in
  at s ~requests:[ press "A" ] 100;
  at s ~events:[ reset 150 ] 160;
  state s;
  [%expect
    {|
    @100 keys A
    @160 A dropped: reset
      [booting, 0 queued, sent none, deadline -]
    |}]

(* the keys of a launch typed to the monitor: A, then B, the last taken at 2001 *)
let launched ?config requests =
  let s = boot ?config () in
  at s ~requests 1002;
  at s ~events:[ fetch 1100 getc ] 1101;
  at s ~events:[ fetch 1200 taken ] 1201;
  at s ~events:[ scan 1300; scan 1310; fetch 1400 getc ] 1401;
  s

let%expect_test "a_launch_ends_in_the_game_policy" =
  let ab = [ key "A"; key "B" ] in
  let s = launched [ Inject.Start ab ] in
  state s;
  at s ~events:[ fetch 2000 taken ] 2001;
  state s;
  (* the program reads the keys itself: a press goes through at once *)
  at s ~requests:[ press "left" ] 2100;
  state s;
  Printf.printf "policy %s\n"
    (match Inject.policy s.inj with Monitor -> "monitor" | Game -> "game");
  [%expect
    {|
    @1101 keys A
    @1201 keys none
    @1201 accepted A at fe6a
    @1401 keys B
      [pressed, 0 queued, sent B, deadline 4001401]
    @2001 keys none
    @2001 accepted B at fe6a
    @2001 the program started: game keys
      [game, 0 queued, sent none, deadline -]
    @2100 keys left
      [game, 0 queued, sent left, deadline 1602100]
    policy game
    |}]

let%expect_test "a_launch_after_a_load_ends_in_the_game_policy" =
  let s = boot () in
  let load = Inject.Load { sha256 = Rk86_engine.Session.digest "x"; entry = 0x100 } in
  at s ~requests:[ load; Launch [ key "A" ] ] 2000;
  at s ~events:[ reset 2000; release 34772; fetch 40000 getc ] 40001;
  at s ~events:[ fetch 41000 taken ] 41001;
  state s;
  [%expect
    {|
    @2000 load 100
    @40001 keys A
    @41001 keys none
    @41001 accepted A at fe6a
    @41001 the program started: game keys
      [game, 0 queued, sent none, deadline -]
    |}]

let%expect_test "a_launch_stays_in_the_monitor_policy_when_asked" =
  let config = { Inject.default with game_on_launch = false } in
  let s = launched ~config [ Inject.Start [ key "A"; key "B" ] ] in
  at s ~events:[ fetch 2000 taken ] 2001;
  state s;
  [%expect
    {|
    @1101 keys A
    @1201 keys none
    @1201 accepted A at fe6a
    @1401 keys B
    @2001 keys none
    @2001 accepted B at fe6a
      [releasing, 0 queued, sent none, deadline 4002001]
    |}]

let%expect_test "a_reset_or_a_load_returns_to_the_monitor_policy" =
  let s = launched [ Inject.Start [ key "A"; key "B" ] ] in
  at s ~events:[ fetch 2000 taken ] 2001;
  at s ~requests:[ Inject.Reset ] 3000;
  state s;
  let s = launched [ Inject.Start [ key "A"; key "B" ] ] in
  at s ~events:[ fetch 2000 taken ] 2001;
  at s ~requests:[ Inject.Load { sha256 = Rk86_engine.Session.digest "x"; entry = 0 } ] 3000;
  state s;
  [%expect
    {|
    @1101 keys A
    @1201 keys none
    @1201 accepted A at fe6a
    @1401 keys B
    @2001 keys none
    @2001 accepted B at fe6a
    @2001 the program started: game keys
    @3000 reset
      [booting, 0 queued, sent none, deadline 16003004]
    @1101 keys A
    @1201 keys none
    @1201 accepted A at fe6a
    @1401 keys B
    @2001 keys none
    @2001 accepted B at fe6a
    @2001 the program started: game keys
    @3000 load 0
      [booting, 0 queued, sent none, deadline 16035772]
    |}]

let%expect_test "a_monitor_request_ends_the_launchs_choice" =
  (* a key typed to the monitor after the launch is not a launch *)
  let s = launched [ Inject.Start [ key "A"; key "B" ] ] in
  at s ~requests:[ Inject.Policy Monitor ] 1500;
  at s ~events:[ fetch 2000 taken ] 2001;
  state s;
  [%expect
    {|
    @1101 keys A
    @1201 keys none
    @1201 accepted A at fe6a
    @1401 keys B
    @2001 keys none
    @2001 accepted B at fe6a
      [releasing, 0 queued, sent none, deadline 4002001]
    |}]

let%expect_test "keys_dropped_for_want_of_a_poll_end_the_launch" =
  let admit = Inject.default.admit in
  let s = boot () in
  at s ~requests:[ Inject.Start [ key "A"; key "B" ] ] 1002;
  at s (1002 + admit);
  at s (1002 + (2 * admit));
  (* a key typed later is the monitor's, not the launch's *)
  at s ~requests:[ tap "C" ] (1002 + (2 * admit) + 100);
  at s ~events:[ fetch (1002 + (2 * admit) + 200) getc ] (1002 + (2 * admit) + 201);
  at s ~events:[ fetch (1002 + (2 * admit) + 300) taken ] (1002 + (2 * admit) + 301);
  state s;
  [%expect
    {|
    @80001002 A dropped: no fresh poll of the monitor
    @160001002 B dropped: no fresh poll of the monitor
    @160001203 keys C
    @160001303 keys none
    @160001303 accepted C at fe6a
      [releasing, 0 queued, sent none, deadline 164001303]
    |}]

(* the clocks of two qualifying reads of A after [c], and the state at each *)
let read_twice s c =
  List.iter
    (fun c ->
      at s ~events:[ down (c - 1) (key "A") ] c;
      state s)
    [ c; c + 100 ]

let%expect_test "a_press_again_before_the_first_read_keeps_the_key_down" =
  let s = game () in
  at s ~requests:[ press "A" ] 100;
  at s ~requests:[ release_key "A" ] 200;
  at s ~requests:[ press "A" ] 300;
  Printf.printf "bound from the new press: +%d ms\n"
    ((Option.get (next_deadline s.inj) - 300) / Inject.ms 1);
  read_twice s 400;
  at s ~requests:[ release_key "A" ] 600;
  state s;
  (* the three at one boundary *)
  at s ~requests:[ press "A"; release_key "A"; press "A" ] 700;
  read_twice s 800;
  (* a repeat of a held key changes nothing *)
  at s ~requests:[ press "A" ] 1000;
  state s;
  [%expect
    {|
    @100 keys A
    bound from the new press: +100 ms
      [game, 0 queued, sent A, deadline -]
      [game, 0 queued, sent A, deadline -]
    @600 keys none
      [game, 0 queued, sent none, deadline -]
    @700 keys A
      [game, 0 queued, sent A, deadline -]
      [game, 0 queued, sent A, deadline -]
      [game, 0 queued, sent A, deadline -]
    |}]

(* US Shift+2 of a host keyboard: two keys to the game, the character "@" to the monitor *)
let shift_down = Inject.Down { physical = key "shift"; monitor = None }
let at_down = Inject.Down { physical = key "2"; monitor = Some (key "@") }

let%expect_test "a_down_after_a_change_to_the_game_policy_is_held" =
  let s = boot () in
  at s ~requests:[ Inject.Policy Game; Down { physical = key "A"; monitor = Some (key "A") } ] 2000;
  at s ~events:[ down 2100 (key "A") ] 2101;
  at s (2101 + (2 * hold));
  state s;
  at s ~requests:[ Inject.Up (key "A") ] (2102 + (2 * hold));
  state s;
  [%expect
    {|
    @2000 keys A
      [game, 0 queued, sent A, deadline -]
    @2242102 keys none
      [game, 0 queued, sent none, deadline -]
    |}]

let%expect_test "a_chord_takes_the_mapping_of_the_policy_at_its_boundary" =
  let two_read = [ down 2100 (key "2"); read ~port:2 2101 ~pa:0 ~data:0xdf ] in
  let s = boot () in
  at s ~requests:[ Inject.Policy Game; shift_down; at_down ] 2000;
  at s ~events:two_read 2102;
  at s ~requests:[ Inject.Up (key "shift") ] 2200;
  state s;
  at s ~requests:[ Inject.Up (key "2") ] 2300;
  state s;
  print_endline "to the monitor";
  let s = game () in
  let chord = [ shift_down; at_down; Inject.Up (key "shift"); Up (key "2") ] in
  at s ~requests:(Inject.Policy Monitor :: chord) 100;
  state s;
  at s ~events:[ fetch 1100 getc ] 1101;
  at s ~events:[ fetch 1200 taken ] 1201;
  state s;
  [%expect
    {|
    @2000 keys 2+shift
    @2200 keys 2
      [game, 0 queued, sent 2, deadline -]
    @2300 keys none
      [game, 0 queued, sent none, deadline -]
    to the monitor
      [idle, 1 queued, sent none, deadline 80000100]
    @1101 keys @
    @1201 keys none
    @1201 accepted @ at fe6a
      [releasing, 0 queued, sent none, deadline 4001201]
    |}]

(* a host that reports every release *)
let reporting () = game ~config:{ Inject.default with releases = true } ()

let stops_at_reads s =
  Printf.printf "stop at reads: %b\n" (Rk86_engine.Stop.mem (Inject.stop s.inj) Ppi_read)

let%expect_test "a_held_key_waits_for_its_release" =
  let s = reporting () in
  at s ~requests:[ press "A" ] 100;
  state s;
  stops_at_reads s;
  let late = 100 + (10 * fallback) in
  at s late;
  state s;
  at s ~events:[ down (late + 50) (key "A") ] (late + 51);
  state s;
  at s ~requests:[ release_key "A" ] (late + 100);
  state s;
  [%expect
    {|
    @100 keys A
      [game, 0 queued, sent A, deadline -]
    stop at reads: false
      [game, 0 queued, sent A, deadline -]
      [game, 0 queued, sent A, deadline -]
    @16000200 keys none
      [game, 0 queued, sent none, deadline -]
    |}]

let%expect_test "two_unread_keys_are_held" =
  let s = reporting () in
  at s ~requests:[ press "A"; press "B" ] 100;
  at s (100 + (10 * fallback));
  state s;
  [%expect {|
    @100 keys A+B
      [game, 0 queued, sent A+B, deadline -]
    |}]

let%expect_test "the_bound_of_an_unread_key_starts_at_its_release" =
  let s = reporting () in
  at s ~requests:[ press "A"; press "B" ] 100;
  let up = 100 + (3 * fallback) in
  (* a blur: every held key is released *)
  at s ~requests:[ release_key "A"; release_key "B" ] up;
  state s;
  stops_at_reads s;
  Printf.printf "bound at +%d ms from the release\n"
    ((Option.get (next_deadline s.inj) - up) / Inject.ms 1);
  (* A is read within the bound, B never *)
  at s ~events:[ down (up + 50) (key "A") ] (up + 51);
  state s;
  at s (up + fallback);
  state s;
  [%expect
    {|
    @100 keys A+B
      [game, 0 queued, sent A+B, deadline 6400100]
    stop at reads: true
    bound at +100 ms from the release
    @4800151 keys B
      [game, 0 queued, sent B, deadline 6400100]
    @6400100 keys none
    @6400100 B not taken in time
      [game, 0 queued, sent none, deadline -]
    |}]
