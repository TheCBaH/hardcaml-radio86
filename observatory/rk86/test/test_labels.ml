open Rk86_observe

let%expect_test "labels" =
  let names = List.sort_uniq compare (List.map fst Labels.all) in
  Printf.printf "%d symbols, %d names\n" (List.length Labels.all) (List.length names);
  List.iter
    (fun name ->
      match Labels.address name with
      | Some a -> Printf.printf "%s %04x\n" name a
      | None -> Printf.printf "%s absent\n" name)
    [ "PROMPT_LOOP"; "CMD_D"; "NOT_A_SYMBOL" ];
  [%expect
    {|
    219 symbols, 219 names
    PROMPT_LOOP f86c
    CMD_D f9c5
    NOT_A_SYMBOL absent
    |}]
