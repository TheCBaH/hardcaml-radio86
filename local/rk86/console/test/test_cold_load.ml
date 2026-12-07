module G = Rk86_console_machine.Gate.Make (Rk86_engine.Cyclesim_engine)

let%expect_test "cold_load" =
  G.cold_load ();
  [%expect
    {| cold load: 14 frames of the monitor, then the program's marker, after the fetch at its entry |}]
