module S = Rk86_console_machine.Debug_scenarios.Make (Rk86_engine.Cyclesim_engine)

let%expect_test "pause" =
  S.paused ();
  [%expect {| pause: ends the command at the next turn |}]

let%expect_test "tstate_steps" =
  S.tstate_steps ();
  [%expect {| T-state steps: a hit on the last clock of a budget is not an expiry |}]

let%expect_test "instruction_steps" =
  S.instruction_steps ();
  [%expect {| instruction steps: the registers are those of the decode |}]

let%expect_test "run_to_break" =
  S.run_to_break ();
  [%expect {| run to a breakpoint: the fetch is taken once |}]

let%expect_test "frame_step" =
  S.frame_step ();
  [%expect {| frame step: a breakpoint interrupts it, the next one reaches the field |}]
