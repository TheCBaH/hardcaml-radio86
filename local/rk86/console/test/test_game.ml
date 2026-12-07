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
  let first = Option.get (Inject.next_deadline s.inj) in
  Printf.printf "the window ends %d clocks after the first read\n" (first - 150);
  (* a repeat of the key before the end *)
  at s ~requests:[ tap "A" ] (first - 1000);
  let second = Option.get (Inject.next_deadline s.inj) in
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
  Printf.printf "bound at +%d ms\n" ((Option.get (Inject.next_deadline s.inj) - 100) / Inject.ms 1);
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
  (* a reset of ours: nothing is pressed over its window, the keys are dropped *)
  at s ~requests:[ Inject.Reset ] 200;
  at s ~requests:[ press "C" ] 201;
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
    @201 C dropped: RESET is held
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
      [game, 0 queued, sent none, deadline -]
    |}]
