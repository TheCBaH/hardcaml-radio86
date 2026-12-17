module S = Rk86_console_machine.Retier_scenarios.Make (Rk86_engine.Cyclesim_engine)

let%expect_test "breaks" =
  S.breaks ();
  [%expect {| breakpoints: kept, removed and added across the switch |}]

let%expect_test "mem" =
  S.mem ();
  [%expect {| memory: both views read the replacement engine |}]
