module S = Rk86_console_machine.Scenarios.Make (Rk86_engine.Cyclesim_engine)

let%expect_test "ruslat" =
  S.ruslat ();
  [%expect {| ruslat: ok |}]
