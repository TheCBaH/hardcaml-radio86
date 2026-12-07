module S = Rk86_console_machine.Loop_scenarios.Make (Rk86_engine.Cyclesim_engine)

let%expect_test "reset_held" =
  S.reset_held ();
  [%expect {| a console reset with a key held: logs identical at slices 1, 997 and 160,000 |}]

let%expect_test "key_and_reset" =
  S.key_and_reset ();
  [%expect {| a key and a reset at one boundary: logs identical at slices 1, 997 and 160,000 |}]
