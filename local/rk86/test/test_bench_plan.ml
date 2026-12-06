(* The key script of a case for the Verilator bench of long runs. *)
open Rk86

let parse text = match Case.parse text with Ok c -> c | Error e -> failwith e

let%expect_test "bench_plan_keys" =
  let show text =
    match Bench_plan.keys (parse text) with
    | Ok keys -> print_string (if keys = "" then "no keys\n" else keys)
    | Error e -> print_endline e
  in
  show "fill 00\ncheckpoint prompt\n";
  show "key A\nkey shift 30\nkey enter\n";
  show "key enter stamp 2 200\n";
  [%expect
    {|
    no keys
    71112 200000000 0
    195556 000000000 0
    266668 000000000 1
    320001 000000000 0
    391113 000000400 0
    515557 000000000 0
    a key held until a stamp needs a run that sees the stamp
    |}]
