module Clock = Rk86_clock

let max53 = Option.get (Clock.of_string "9007199254740991")

let raises f =
  match f () with
  | _ -> print_endline "no exception"
  | exception Invalid_argument m -> print_endline m

let%expect_test "nothing leaves 2^53 - 1" =
  print_endline (Clock.to_string max53);
  List.iter
    (fun s -> print_endline (if Clock.of_string s = None then "rejected" else s))
    [ "9007199254740992"; "9007199254740993"; "99999999999999999999" ];
  raises (fun () -> Clock.add_int max53 1);
  raises (fun () -> Clock.add max53 max53);
  raises (fun () -> Clock.mul_int max53 2);
  raises (fun () -> Clock.of_int64 9007199254740992L);
  [%expect
    {|
    9007199254740991
    rejected
    rejected
    rejected
    Rk86_clock: out of range
    Rk86_clock: out of range
    Rk86_clock: out of range
    Rk86_clock: out of range
    |}]
