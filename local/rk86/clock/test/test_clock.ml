module Clock = Rk86_clock

let c = Clock.of_int

let raises f =
  match f () with
  | _ -> print_endline "no exception"
  | exception Invalid_argument m -> print_endline m

let%expect_test "arithmetic" =
  let t = Clock.add_int (c 1_000_000) 160_000 in
  Printf.printf "%s %d %s %d\n" (Clock.to_string t) (Clock.to_int t)
    (Clock.to_string (Clock.add t (Clock.mul_int (c 65536) 65536)))
    (Clock.diff (c 3) t);
  Printf.printf "%s %d %d\n"
    (Clock.to_string (Clock.delta t (c 1)))
    (Clock.compare t (c 0))
    (Bool.to_int (Clock.equal Clock.zero (c 0)));
  [%expect {|
    1160000 1160000 4296127296 -1159997
    1159999 1 1
    |}];
  raises (fun () -> c (-1));
  raises (fun () -> Clock.add_int Clock.zero (-1));
  raises (fun () -> Clock.delta (c 1) (c 2));
  raises (fun () -> Clock.mul_int (c 1) (-1));
  [%expect
    {|
    Rk86_clock: out of range
    Rk86_clock: out of range
    Rk86_clock: out of range
    Rk86_clock: out of range
    |}]

let%expect_test "capped" =
  let at later = Clock.capped (c later) (c 10) ~cap:100 in
  Printf.printf "%d %d %d %d\n" (at 9) (at 10) (at 11) (at 1_000_000);
  [%expect {| 0 0 1 100 |}]

let%expect_test "decimal" =
  let show s =
    match Clock.of_string s with
    | Some t -> Printf.printf "%s -> %s\n" s (Clock.to_string t)
    | None -> Printf.printf "%S rejected\n" s
  in
  List.iter show [ "0"; "007"; "2147483648"; "4294967296"; "9007199254740991" ];
  List.iter show [ ""; "-1"; "+1"; "1e3"; "0x10"; "1_000"; " 1" ];
  [%expect
    {|
    0 -> 0
    007 -> 7
    2147483648 -> 2147483648
    4294967296 -> 4294967296
    9007199254740991 -> 9007199254740991
    "" rejected
    "-1" rejected
    "+1" rejected
    "1e3" rejected
    "0x10" rejected
    "1_000" rejected
    " 1" rejected
    |}];
  Printf.printf "%Ld\n" (Clock.to_int64 (Clock.of_int64 9007199254740991L));
  raises (fun () -> Clock.of_int64 (-1L));
  [%expect {|
    9007199254740991
    Rk86_clock: out of range
    |}]
