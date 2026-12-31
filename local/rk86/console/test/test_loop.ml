module S = Rk86_console_machine.Loop_scenarios.Make (Rk86_engine.Cyclesim_engine)

let%expect_test "hand_written" =
  S.hand_written ();
  [%expect {| hand-written logs: the windows are enforced |}]

let%expect_test "load_schedule" =
  S.load_schedule ();
  [%expect {| the load schedule: logs identical at slices 1, 997 and 160,000 |}]

let%expect_test "split_load_game" =
  S.split_load_game ();
  [%expect {| a game press during a split load: logs identical at slices 1, 997 and 160,000 |}]

let%expect_test "unmodelled_notes" =
  S.unmodelled ();
  [%expect
    {|
    the program uses an 8255 feature that is not modelled
    the program uses a ROM-disk feature that is not modelled
    the program uses an 8255 feature that is not modelled
    the program uses a ROM-disk feature that is not modelled
    |}]
