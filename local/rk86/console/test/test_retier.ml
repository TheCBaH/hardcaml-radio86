module S = Rk86_console_machine.Retier_scenarios.Make (Rk86_engine.Cyclesim_engine)

let%expect_test "inside_load" =
  S.inside_load ();
  [%expect {| a switch inside a load: the same as a run in the new tier, both ways |}]

let%expect_test "after_press" =
  S.after_press ();
  [%expect {| a press across the switch: the same as a run in the new tier, both ways |}]

let%expect_test "cancel" =
  S.cancel ();
  [%expect {| a cancelled switch: the loop goes on in its tier, with what was asked meanwhile |}]

let%expect_test "failure" =
  S.failure ();
  [%expect {| a failed switch: the loop goes on in its tier, with what was asked meanwhile |}]

let%expect_test "refusals" =
  S.refusals ();
  [%expect {| a switch in place that cannot be made: the loop goes on in its tier |}]
