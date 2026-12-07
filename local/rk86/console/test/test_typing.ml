module S = Rk86_console_machine.Scenarios.Make (Rk86_engine.Cyclesim_engine)

let%expect_test "typing" =
  S.typing ();
  [%expect {| typing: ok |}]
