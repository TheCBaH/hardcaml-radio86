module G = Rk86_console_machine.Gate.Make (Rk86_engine.Cyclesim_engine)

let case =
  match
    Rk86.Case.parse (In_channel.with_open_text "../../cases/boot.case" In_channel.input_all)
  with
  | Ok c -> c
  | Error e -> failwith e

let%expect_test "boot" =
  G.screen ~name:"boot" case;
  [%expect {| boot: the grid equals the reference's over 3 fields |}]
