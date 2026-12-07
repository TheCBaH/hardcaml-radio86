(* The monitor policy of the injector, transition by transition, on synthetic events. *)
open Unit
open Rk86_console_lib

let m = Inject.ms

let%expect_test "boot" =
  let s = start () in
  at s ~events:[ reset 0; release 4 ] 5 ~requests:[ tap "G" ];
  state s;
  at s ~events:[ fetch 300 putc; scan 400 ] 500;
  state s;
  at s ~events:[ fetch 1000 getc ] 1001;
  state s;
  [%expect
    {|
      [booting, 1 queued, sent none, deadline 16000004]
      [booting, 1 queued, sent none, deadline 16000004]
    @1001 keys G
      [pressed, 0 queued, sent G, deadline 4001001]
    |}]

let%expect_test "taken_and_released" =
  let s = start () in
  at s ~events:[ reset 0; release 4; fetch 1000 getc ] 1001 ~requests:[ tap "G"; tap "G" ];
  state s;
  (* the first poll after the requests presses; the queue was empty at the earlier one *)
  at s ~events:[ fetch 1100 getc ] 1101;
  state s;
  at s ~events:[ fetch 5000 taken ] 5001;
  state s;
  (* one scan clear is not enough, the key is up for the second *)
  at s ~events:[ scan 5100 ] 5200;
  state s;
  at s ~events:[ scan 5300; fetch 5400 getc ] 5401;
  state s;
  [%expect
    {|
      [idle, 2 queued, sent none, deadline 80001001]
    @1101 keys G
      [pressed, 1 queued, sent G, deadline 4001101]
    @5001 keys none
    @5001 accepted G at fe6a
      [releasing, 1 queued, sent none, deadline 4005001]
      [releasing, 1 queued, sent none, deadline 4005001]
    @5401 keys G
      [pressed, 0 queued, sent G, deadline 4005401]
    |}]

let%expect_test "evidence_before_the_applied_clock" =
  let s = boot () in
  at s ~requests:[ tap "A" ] 1002;
  (* the press is decided at 1100 and applied at 1200: the take at 1150 is not of this press *)
  at s ~events:[ fetch 1100 getc; fetch 1150 taken ] 1200;
  state s;
  at s ~events:[ fetch 1300 taken; scan 1310; scan 1320 ] 1400;
  state s;
  (* the scans of the batch that took the key began before the release was applied *)
  at s ~events:[ scan 1410; scan 1420 ] 1500;
  state s;
  [%expect
    {|
    @1200 keys A
      [pressed, 0 queued, sent A, deadline 4001200]
    @1400 keys none
    @1400 accepted A at fe6a
      [releasing, 0 queued, sent none, deadline 4001400]
      [idle, 0 queued, sent none, deadline -]
    |}]

let%expect_test "f4_goes_ahead_and_waits" =
  let s = boot () in
  at s ~requests:[ tap "A"; tap "B" ] 1002;
  at s ~events:[ fetch 1100 getc ] 1101;
  (* the F4 passes B but not A, which is in flight *)
  at s ~requests:[ tap "f4" ] 1200;
  state s;
  Printf.printf "stop at %s\n"
    (if Inject.stop s.inj = Rk86_engine.Stop.of_list [ Watched_fetch ] then "fetches" else "other");
  at s ~events:[ fetch 1300 taken; scan 1310 ] 1400;
  state s;
  Printf.printf "stop also at %s\n"
    (if Rk86_engine.Stop.mem (Inject.stop s.inj) Ppi_read then "reads" else "fetches");
  at s ~events:[ scan 1410; scan 1415 ] 1420;
  state s;
  at s ~events:[ fetch 1500 f4_at ] 1501;
  state s;
  [%expect
    {|
    @1101 keys A
      [pressed, 2 queued, sent A, deadline 4001101]
    stop at fetches
    @1400 keys none
    @1400 accepted A at fe6a
      [releasing, 2 queued, sent none, deadline 4001400]
    stop also at reads
    @1420 keys f4
      [pressed, 1 queued, sent f4, deadline 4001420]
    @1501 keys none
    @1501 accepted f4 at f9aa
      [releasing, 1 queued, sent none, deadline 4001501]
    |}]

let%expect_test "f4_at_the_prompt_and_ruslat" =
  let s = boot () in
  at s ~requests:[ tap "f4" ] 1002;
  at s ~events:[ fetch 1100 taken ] 1101;
  state s;
  at s ~events:[ scan 1110; scan 1120 ] 1130;
  state s;
  at s ~requests:[ tap "ruslat" ] 1200;
  state s;
  at s ~events:[ fetch 1300 putc; fetch 1400 taken ] 1401;
  state s;
  at s ~events:[ fetch 1500 ruslat_at ] 1501;
  state s;
  [%expect
    {|
    @1002 keys f4
    @1101 keys none
    @1101 accepted f4 at fe6a
      [releasing, 0 queued, sent none, deadline 4001101]
      [idle, 0 queued, sent none, deadline -]
    @1200 keys ruslat
      [pressed, 0 queued, sent ruslat, deadline 4001200]
      [pressed, 0 queued, sent ruslat, deadline 4001200]
    @1501 keys none
    @1501 accepted ruslat at fe51
      [releasing, 0 queued, sent none, deadline 4001501]
    |}]

(* A is in flight; the rest is requested while it is *)
let in_flight ?config rest =
  let s = boot ?config () in
  at s ~requests:[ tap "A" ] 1002;
  at s ~events:[ fetch 1100 getc ] 1101;
  at s ~requests:rest 1102;
  s

let%expect_test "timeout_and_drain" =
  let s = in_flight [ tap "B"; tap "f4" ] in
  (* the deadline falls with no event: A is released and keeps the slot *)
  let d = Option.get (Inject.next_deadline s.inj) in
  at s d;
  state s;
  (* the scans of the drain count, but the slot is not free until a watched fetch *)
  at s ~events:[ scan (d + 10); scan (d + 20) ] (d + 30);
  state s;
  at s ~events:[ fetch (d + 100) getc ] (d + 101);
  state s;
  [%expect
    {|
    @1101 keys A
    @4001101 keys none
    @4001101 A not taken in time
      [draining, 2 queued, sent none, deadline 4801101]
      [draining, 2 queued, sent none, deadline 4801101]
    @4001202 keys f4
      [pressed, 1 queued, sent f4, deadline 8001202]
    |}]

let%expect_test "late_completion" =
  let s = in_flight [ tap "f4" ] in
  let d = Option.get (Inject.next_deadline s.inj) in
  at s d;
  (* the take of A, after its release: its own, late; F4 is not touched by it *)
  at s ~events:[ fetch (d + 50) taken; scan (d + 60); scan (d + 70) ] (d + 80);
  state s;
  at s ~events:[ fetch (d + 200) taken ] (d + 201);
  state s;
  [%expect
    {|
    @1101 keys A
    @4001101 keys none
    @4001101 A not taken in time
    @4001181 keys f4
    @4001181 late completion of A at fe6a
      [pressed, 0 queued, sent f4, deadline 8001181]
    @4001302 keys none
    @4001302 accepted f4 at fe6a
      [releasing, 0 queued, sent none, deadline 8001302]
    |}]

let%expect_test "resync_by_the_next_poll" =
  let s = in_flight [] in
  let d = Option.get (Inject.next_deadline s.inj) in
  at s d;
  (* a poll before the release was applied is not a resynchronisation *)
  at s ~events:[ fetch (d - 5) getc ] (d + 1);
  state s;
  at s ~events:[ fetch (d + 100) putc ] (d + 101);
  state s;
  [%expect
    {|
    @1101 keys A
    @4001101 keys none
    @4001101 A not taken in time
      [draining, 0 queued, sent none, deadline 4801101]
      [releasing, 0 queued, sent none, deadline 8001202]
    |}]

let%expect_test "drain_with_no_fetch" =
  let s = in_flight [ tap "B" ] in
  let d = Option.get (Inject.next_deadline s.inj) in
  at s d;
  state s;
  let stall = Option.get (Inject.next_deadline s.inj) in
  Printf.printf "stall report at +%d ms\n" ((stall - d) / m 1);
  at s stall;
  state s;
  (* B is not pressed, and falls to its admission deadline *)
  let admit = Option.get (Inject.next_deadline s.inj) in
  at s admit;
  state s;
  [%expect
    {|
    @1101 keys A
    @4001101 keys none
    @4001101 A not taken in time
      [draining, 1 queued, sent none, deadline 4801101]
    stall report at +50 ms
    @4801101 no watched fetch since A was released
      [draining, 1 queued, sent none, deadline 80001102]
    @80001102 B dropped: no fresh poll of the monitor
      [draining, 0 queued, sent none, deadline -]
    |}]

let%expect_test "queue_after_boot_with_no_poll" =
  let s = boot () in
  at s ~requests:[ tap "A" ] 5000;
  let admit = Option.get (Inject.next_deadline s.inj) in
  Printf.printf "admission at +%d ms\n" ((admit - 5000) / m 1);
  at s admit;
  state s;
  [%expect
    {|
    admission at +5000 ms
    @80005000 A dropped: no fresh poll of the monitor
      [idle, 0 queued, sent none, deadline -]
    |}]

let%expect_test "boot_deadline_from_the_release" =
  let s = start () in
  at s ~requests:[ tap "A" ] 1;
  state s;
  (* the falling edge is the only record of its batch *)
  at s ~events:[ release 40 ] 100;
  let d = Option.get (Inject.next_deadline s.inj) in
  Printf.printf "boot deadline %d = release + %d ms\n" d ((d - 40) / m 1);
  at s d;
  state s;
  at s ~requests:[ tap "B" ] (d + 1);
  (* a late monitor is ready all the same *)
  at s ~events:[ fetch (d + 100) getc ] (d + 101);
  at s ~requests:[ tap "B" ] (d + 200);
  at s ~events:[ fetch (d + 300) getc ] (d + 301);
  state s;
  [%expect
    {|
      [booting, 1 queued, sent none, deadline 16000004]
    boot deadline 16000040 = release + 1000 ms
    @16000040 A dropped: no boot
    @16000040 the monitor did not boot, 1 keys dropped
      [boot-failed, 0 queued, sent none, deadline -]
    @16000041 B dropped: the monitor did not boot
    @16000341 keys B
      [pressed, 0 queued, sent B, deadline 20000341]
    |}]

let%expect_test "three_way_boundary" =
  let s = in_flight [] in
  let d = Option.get (Inject.next_deadline s.inj) in
  (* the take on the last clock before the deadline, a request at the boundary *)
  at s ~events:[ fetch (d - 1) taken ] d ~requests:[ tap "f4" ];
  state s;
  [%expect
    {|
    @1101 keys A
    @4001101 keys none
    @4001101 accepted A at fe6a
      [releasing, 1 queued, sent none, deadline 8001101]
    |}]

let%expect_test "reset_of_the_guest" =
  let s = in_flight [ tap "B" ] in
  at s ~events:[ reset 2000 ] 2010;
  state s;
  at s ~events:[ release 2004 ] 2020;
  state s;
  [%expect
    {|
    @1101 keys A
    @2010 A dropped: reset
    @2010 B dropped: reset
      [booting, 0 queued, sent none, deadline -]
      [booting, 0 queued, sent none, deadline 16002004]
    |}]

let%expect_test "reset_and_load_requests" =
  let s = in_flight [ tap "B" ] in
  (* only the reset: the key action of this boundary is dropped, and a key after it is kept *)
  at s ~requests:[ Inject.Reset; tap "C" ] 1200;
  state s;
  at s ~requests:[ Inject.Reset ] 1202;
  at s ~requests:[ tap "D" ] 1203;
  (* its own assertion does not clear the keys requested after it *)
  at s ~events:[ reset 1200; release 1204 ] 1205;
  state s;
  at s ~events:[ fetch 3000 getc ] 3001;
  state s;
  let s = boot () in
  at s ~requests:[ Inject.Load { sha256 = Session.digest "x"; entry = 0x100 } ] 2000;
  state s;
  [%expect
    {|
    @1101 keys A
    @1200 reset
    @1200 A dropped: reset
    @1200 B dropped: reset
      [booting, 1 queued, sent none, deadline 16001204]
    @1202 refused: reset or load at 1202 inside the RESET window [1200, 1204]
      [booting, 2 queued, sent none, deadline 16001204]
    @3001 keys C
      [pressed, 1 queued, sent C, deadline 4003001]
    @2000 load 100
      [booting, 0 queued, sent none, deadline 16034772]
    |}]

let%expect_test "final" =
  let s = boot () in
  at s ~requests:[ tap "A" ] 1002;
  at s ~final:true ~events:[ fetch 1100 getc ] 1101;
  state s;
  [%expect {| [idle, 1 queued, sent none, deadline 80001002] |}]

let%expect_test "modifiers_wrap_the_key" =
  let s = boot () in
  at s ~requests:[ Inject.Press (key ~shift:true "2"); Inject.Release (key ~shift:true "2") ] 1002;
  at s ~events:[ fetch 1100 getc ] 1101;
  at s ~events:[ fetch 1200 taken ] 1201;
  at s ~requests:[ tap "shift" ] 1300;
  state s;
  [%expect
    {|
    @1101 keys 2+shift
    @1201 keys none
    @1201 accepted shift+2 at fe6a
    @1300 shift dropped: a modifier alone has no character
      [releasing, 0 queued, sent none, deadline 4001201]
    |}]

let%expect_test "two_keys_at_a_boundary" =
  let s = boot () in
  at s ~requests:[ tap "A"; tap "B" ] 1002;
  at s ~events:[ fetch 1100 getc ] 1101;
  at s ~events:[ fetch 1200 taken ] 1201;
  at s ~events:[ scan 1210; scan 1220 ] 1230;
  at s ~events:[ fetch 1300 getc ] 1301;
  at s ~events:[ fetch 1400 taken ] 1401;
  state s;
  [%expect
    {|
    @1101 keys A
    @1201 keys none
    @1201 accepted A at fe6a
    @1301 keys B
    @1401 keys none
    @1401 accepted B at fe6a
      [releasing, 0 queued, sent none, deadline 4001401]
    |}]

let%expect_test "launch_keys" =
  List.iter
    (fun e -> print_endline (String.concat " " (List.map Inject.name (Inject.launch_keys e))))
    [ 0; 0x1; 0xabcd; 0x7fff ];
  [%expect {|
    G 0 enter
    G 1 enter
    G A B C D enter
    G 7 F F F enter
    |}]

let%expect_test "launch_follows_a_load" =
  let load = Inject.Load { sha256 = Session.digest "x"; entry = 0x100 } in
  let launch = Inject.Launch (Inject.launch_keys 0x100) in
  (* a taken load: its keys wait for the monitor and are typed after the window *)
  let s = boot () in
  at s ~requests:[ load; launch ] 2000;
  state s;
  at s ~events:[ reset 2000; release 34772; fetch 40000 getc ] 40001;
  state s;
  (* a refused load leaves the monitor alone *)
  let s = boot () in
  at s ~requests:[ Inject.Reset ] 2000;
  at s ~requests:[ load; launch ] 2002;
  state s;
  [%expect
    {|
    @2000 load 100
      [booting, 5 queued, sent none, deadline 16034772]
    @40001 keys G
      [pressed, 4 queued, sent G, deadline 4040001]
    @2000 reset
    @2002 refused: reset or load at 2002 inside the RESET window [2000, 2004]
      [booting, 0 queued, sent none, deadline 16002004]
    |}]
