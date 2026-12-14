module Clock = Rk86_clock

let%expect_test "int63 goes on past 2^53, to max_int" =
  let t = Clock.add_int (Option.get (Clock.of_string "9007199254740992")) 1 in
  print_endline (Clock.to_string t);
  let top = Clock.of_int max_int in
  let outside f = match f () with _ -> false | exception Invalid_argument _ -> true in
  Printf.printf "%b %b %b\n"
    (outside (fun () -> Clock.add_int top 1))
    (outside (fun () -> Clock.mul_int top 2))
    (Clock.of_string (string_of_int max_int ^ "0") = None);
  [%expect {|
    9007199254740993
    true true true
    |}]
