(* The pacer on an injected clock: the machine is a number of clocks a second, and sleeping moves the
   clock. *)
module Pacer = Rk86_console_lib.Pacer

type world = {
  mutable wall : float;  (** milliseconds, as [slept] *)
  mutable cycle : int;
  mutable slept : float;
  mutable sleeps : int;
  mutable biggest : int;
}

let world () = { wall = 1000.; cycle = 0; slept = 0.; sleeps = 0; biggest = 0 }

let pacer ?speed w =
  Pacer.create
    ~now:(fun () -> w.wall)
    ~sleep:(fun ms ->
      w.slept <- w.slept +. ms;
      w.sleeps <- w.sleeps + 1;
      w.wall <- w.wall +. ms)
    ?speed ~cycle:Rk86_clock.zero ()

(* one round of the loop at [cps] clocks a second; [extra] is wall time lost outside the engine *)
let round ?(extra = 0.) w p ~cps =
  let clocks = Pacer.slice p in
  let ms = float_of_int clocks /. float_of_int (cps / 1000) in
  w.wall <- w.wall +. ms +. extra;
  w.cycle <- w.cycle + clocks;
  w.biggest <- max w.biggest clocks;
  Pacer.after_round p ~cycle:(Rk86_clock.of_int w.cycle) ~clocks ~ms;
  clocks

let%expect_test "an engine faster than real time sleeps" =
  let w = world () in
  let p = pacer w in
  let start = w.wall in
  for _ = 1 to 300 do
    ignore (round w p ~cps:100_000_000)
  done;
  let wall = w.wall -. start and machine = w.cycle / 16_000 in
  Printf.printf "machine %d ms, wall %.0f ms\n" machine wall;
  Printf.printf "slept: %b, slice %d, biggest %d, speed %d%%\n" (w.sleeps > 0) (Pacer.slice p)
    w.biggest (Pacer.percent p);
  [%expect
    {|
    machine 3000 ms, wall 3000 ms
    slept: true, slice 160000, biggest 160000, speed 100%
    |}]

let%expect_test "a slow engine does not catch up" =
  let w = world () in
  let p = pacer w in
  let start = w.wall in
  for _ = 1 to 300 do
    ignore (round w p ~cps:8_000_000)
  done;
  let wall = w.wall -. start and machine = w.cycle / 16_000 in
  Printf.printf "machine %d ms, wall %.0f ms\n" machine wall;
  Printf.printf "sleeps %d, biggest %d, slice %d, speed %d%%\n" w.sleeps w.biggest (Pacer.slice p)
    (Pacer.percent p);
  [%expect
    {|
    machine 1505 ms, wall 3010 ms
    sleeps 0, biggest 160000, slice 80000, speed 50%
    |}]

let%expect_test "a stall drops the lag" =
  let w = world () in
  let p = pacer w in
  for _ = 1 to 50 do
    ignore (round w p ~cps:100_000_000)
  done;
  ignore (round ~extra:2000. w p ~cps:100_000_000);
  let before = w.wall and cycle = w.cycle and sleeps = w.sleeps in
  let rounds = 100 in
  for _ = 1 to rounds do
    ignore (round w p ~cps:100_000_000)
  done;
  let wall = w.wall -. before and machine = (w.cycle - cycle) / 16_000 in
  Printf.printf "after the stall: machine %d ms, wall %.0f ms, sleeps %d of %d\n" machine wall
    (w.sleeps - sleeps) rounds;
  Printf.printf "biggest slice %d\n" w.biggest;
  [%expect
    {|
    after the stall: machine 1000 ms, wall 1000 ms, sleeps 100 of 100
    biggest slice 160000
    |}]

let%expect_test "the slice follows the throughput" =
  let w = world () in
  let p = pacer ~speed:Max w in
  let show tag = Printf.printf "%s: slice %d\n" tag (Pacer.slice p) in
  show "start";
  for _ = 1 to 30 do
    ignore (round w p ~cps:50_000_000)
  done;
  show "50 M/s";
  let rounds = ref 0 in
  while Pacer.slice p > 60_000 do
    incr rounds;
    ignore (round w p ~cps:5_000_000)
  done;
  Printf.printf "5 M/s: within %d rounds, slice %d\n" !rounds (Pacer.slice p);
  for _ = 1 to 30 do
    ignore (round w p ~cps:5_000_000)
  done;
  show "settled";
  for _ = 1 to 30 do
    ignore (round w p ~cps:200_000_000)
  done;
  show "200 M/s";
  Printf.printf "no sleep at max: %b\n" (w.sleeps = 0);
  [%expect
    {|
    start: slice 4000000
    50 M/s: slice 500000
    5 M/s: within 14 rounds, slice 58018
    settled: slice 50001
    200 M/s: slice 1999651
    no sleep at max: true
    |}]

let%expect_test "the speed caps the slice" =
  let w = world () in
  List.iter
    (fun speed ->
      let p = pacer ~speed w in
      for _ = 1 to 30 do
        ignore (round w p ~cps:200_000_000)
      done;
      Printf.printf "%s: slice %d\n" (Pacer.speed_to_string speed) (Pacer.slice p))
    [ Pacer.Real; Times 2; Times 4; Max ];
  [%expect
    {|
    100%: slice 160000
    x2: slice 320000
    x4: slice 640000
    max: slice 2000000
    |}]

let%expect_test "changing the speed" =
  let w = world () in
  let p = pacer w in
  let s = ref Pacer.Real in
  for _ = 1 to 5 do
    Printf.printf "%s -> " (Pacer.speed_to_string !s);
    s := Pacer.next !s
  done;
  print_newline ();
  for _ = 1 to 100 do
    ignore (round w p ~cps:100_000_000)
  done;
  Pacer.set_speed p ~cycle:(Rk86_clock.of_int w.cycle) Max;
  let wall = w.wall in
  for _ = 1 to 50 do
    ignore (round w p ~cps:100_000_000)
  done;
  Printf.printf "max: wall %.0f ms for %d ms of machine\n" (w.wall -. wall) (50 * 160_000 / 16_000);
  Pacer.set_speed p ~cycle:(Rk86_clock.of_int w.cycle) Real;
  let sleeps = w.sleeps in
  for _ = 1 to 50 do
    ignore (round w p ~cps:100_000_000)
  done;
  Printf.printf "back at 100%%: sleeps again %b, label %s\n" (w.sleeps > sleeps) (Pacer.label p);
  [%expect
    {|
    100% -> x2 -> x4 -> max -> 100% ->
    max: wall 500 ms for 500 ms of machine
    back at 100%: sleeps again true, label 100%
    |}]
