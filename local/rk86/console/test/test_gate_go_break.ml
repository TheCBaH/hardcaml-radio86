module G = Rk86_console_machine.Gate.Make (Rk86_engine.Cyclesim_engine)

let case =
  match
    Rk86.Case.parse (In_channel.with_open_text "../../cases/go_break.case" In_channel.input_all)
  with
  | Ok c -> c
  | Error e -> failwith e

let%expect_test "go_break" =
  G.screen ~name:"go_break" case;
  [%expect {| go_break: the grid equals the reference's over 3 fields |}]
