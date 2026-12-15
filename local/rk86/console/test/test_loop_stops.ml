module S = Rk86_console_machine.Stop_scenarios.Make (Rk86_engine.Cyclesim_engine)

let%expect_test "memory" =
  S.mem ();
  [%expect
    {|
    memory: both views read what the engine reads
    memory: both views read what the engine reads
    |}]

let%expect_test "round_limit" =
  S.limit ();
  [%expect {| round limit: shorter than the slice, the input on its last clock is delivered once |}]
