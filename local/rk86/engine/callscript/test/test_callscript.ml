let script =
  "create full keep=0,1 watch=65123 image=zero\n\
   create console keep= watch= image=a-0.bin\n\
   stage 00ff a-0.bin\n\
   action 12 2 -9223372036854775808 7\n\
   run 8589934592 3\n\
   break 65535 1\n\
   run 1 63\n\
   ram 30416 2340\n\
   close\n"

let%expect_test "a script reads back as printed" =
  (match Callscript.parse script with
  | Ok ops ->
      List.iter (fun op -> print_endline (Callscript.print op)) ops;
      assert (String.concat "" (List.map (fun op -> Callscript.print op ^ "\n") ops) = script)
  | Error m -> print_endline m);
  [%expect
    {|
    create full keep=0,1 watch=65123 image=zero
    create console keep= watch= image=a-0.bin
    stage 00ff a-0.bin
    action 12 2 -9223372036854775808 7
    run 8589934592 3
    break 65535 1
    run 1 63
    ram 30416 2340
    close
    |}]

let%expect_test "what a script refuses" =
  List.iter
    (fun line ->
      match Callscript.parse ("close\n" ^ line) with
      | Ok _ -> Printf.printf "%S accepted\n" line
      | Error m -> print_endline m)
    [
      "walk 1";
      "run 1";
      "run -1 0";
      "run 0x10 0";
      "run 1 64";
      "break 1 2";
      "break 1";
      "action 1 0 18446744073709551615 0";
      "create half keep=0 watch=0 image=zero";
      "create full keep=a watch=0 image=zero";
      "stage 00 ../a";
      "create full keep=0 watch=0 image=/etc/passwd";
      "\nclose";
    ];
  [%expect
    {|
    line 2: unknown operation "walk 1"
    line 2: unknown operation "run 1"
    line 2: not a number: "-1"
    line 2: not a number: "0x10"
    line 2: not a stop mask: "64"
    line 2: not 0 or 1: "2"
    line 2: unknown operation "break 1"
    line 2: not a 64-bit number: "18446744073709551615"
    line 2: unknown tier "half"
    line 2: not a number: "a"
    line 2: not a file name: "../a"
    line 2: not a file name: "/etc/passwd"
    line 2: unknown operation ""
    |}]
