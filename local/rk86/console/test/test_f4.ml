module S = Rk86_console_machine.Scenarios.Make (Rk86_engine.Cyclesim_engine)

let%expect_test "f4_prompt" =
  S.f4_prompt ();
  [%expect {| f4 at the prompt: ok |}]
