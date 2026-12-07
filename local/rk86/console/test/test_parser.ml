(* The terminal parser on byte strings: what each form gives, across splits and timeouts. *)
open Rk86_console_lib
module P = Term.Parser

let show events = List.iter (fun e -> print_endline ("  " ^ P.to_string e)) events

(* each string is one read, at the same instant *)
let reads ?(esc_timeout = 0.025) chunks =
  let p = P.create ~esc_timeout () in
  List.iteri
    (fun i chunk ->
      Printf.printf "read %d (%d bytes)\n" i (String.length chunk);
      show (P.feed p ~now:0. chunk))
    chunks;
  Printf.printf "pending %d\n" (P.pending p)

let%expect_test "legacy" =
  List.iter
    (fun s ->
      Printf.printf "%S:\n" s;
      reads [ s ])
    [
      "a";
      "Z";
      " ";
      "\r";
      "\t";
      "\127";
      "\003";
      "\n";
      "\029";
      "\027[A";
      "\027[B";
      "\027OP";
      "\027OS";
      "\027[15~";
      "\027[24~";
      "\027[1;5C";
      "\027[H";
      "\027[5~";
      "\027[Z";
      "\xd0\x96";
      "\027x";
      "ab\027[Dc";
    ];
  [%expect
    {|
    "a":
    read 0 (1 bytes)
      press a text=U+0061
    pending 0
    "Z":
    read 0 (1 bytes)
      press Z text=U+005A
    pending 0
    " ":
    read 0 (1 bytes)
      press U+0020 text=U+0020
    pending 0
    "\r":
    read 0 (1 bytes)
      press Enter
    pending 0
    "\t":
    read 0 (1 bytes)
      press Tab
    pending 0
    "\127":
    read 0 (1 bytes)
      press Backspace
    pending 0
    "\003":
    read 0 (1 bytes)
      press c+ctrl
    pending 0
    "\n":
    read 0 (1 bytes)
      press j+ctrl
    pending 0
    "\029":
    read 0 (1 bytes)
      press ]+ctrl
    pending 0
    "\027[A":
    read 0 (3 bytes)
      press Up
    pending 0
    "\027[B":
    read 0 (3 bytes)
      press Down
    pending 0
    "\027OP":
    read 0 (3 bytes)
      press F1
    pending 0
    "\027OS":
    read 0 (3 bytes)
      press F4
    pending 0
    "\027[15~":
    read 0 (5 bytes)
      press F5
    pending 0
    "\027[24~":
    read 0 (5 bytes)
      press F12
    pending 0
    "\027[1;5C":
    read 0 (6 bytes)
      press Right+ctrl
    pending 0
    "\027[H":
    read 0 (3 bytes)
      press Home
    pending 0
    "\027[5~":
    read 0 (4 bytes)
      press PageUp
    pending 0
    "\027[Z":
    read 0 (3 bytes)
      press Tab+shift
    pending 0
    "\208\150":
    read 0 (2 bytes)
      press U+0416 text=U+0416
    pending 0
    "\027x":
    read 0 (2 bytes)
      press x+alt text=U+0078
    pending 0
    "ab\027[Dc":
    read 0 (6 bytes)
      press a text=U+0061
      press b text=U+0062
      press Left
      press c text=U+0063
    pending 0
    |}]

let%expect_test "kitty" =
  List.iter
    (fun s ->
      Printf.printf "%S:\n" s;
      reads [ s ])
    [
      "\027[97u";
      "\027[97;5u";
      "\027[97;5:3u";
      "\027[50:64;2;34u";
      "\027[50;2u";
      "\027[97:65:97;2;65u";
      "\027[13u";
      "\027[27;1:3u";
      "\027[1;1:3A";
      "\027[1;2:2B";
      "\027[A";
      "\027[15;1:3~";
      "\027[3;5~";
      "\027[1;1:3P";
      "\027[1;1:3S";
      "\027[57376u";
      "\027[57441;2u";
      "\027[0;;1087:1088u";
      "\027[0u";
    ];
  [%expect
    {|
    "\027[97u":
    read 0 (5 bytes)
      press a
    pending 0
    "\027[97;5u":
    read 0 (7 bytes)
      press a+ctrl
    pending 0
    "\027[97;5:3u":
    read 0 (9 bytes)
      release a+ctrl
    pending 0
    "\027[50:64;2;34u":
    read 0 (13 bytes)
      press 2+shift shifted=U+0040 text=U+0022
    pending 0
    "\027[50;2u":
    read 0 (7 bytes)
      press 2+shift
    pending 0
    "\027[97:65:97;2;65u":
    read 0 (16 bytes)
      press a+shift shifted=U+0041 base=U+0061 text=U+0041
    pending 0
    "\027[13u":
    read 0 (5 bytes)
      press Enter
    pending 0
    "\027[27;1:3u":
    read 0 (9 bytes)
      release Escape
    pending 0
    "\027[1;1:3A":
    read 0 (8 bytes)
      release Up
    pending 0
    "\027[1;2:2B":
    read 0 (8 bytes)
      repeat Down+shift
    pending 0
    "\027[A":
    read 0 (3 bytes)
      press Up
    pending 0
    "\027[15;1:3~":
    read 0 (9 bytes)
      release F5
    pending 0
    "\027[3;5~":
    read 0 (6 bytes)
      press Delete+ctrl
    pending 0
    "\027[1;1:3P":
    read 0 (8 bytes)
      release F1
    pending 0
    "\027[1;1:3S":
    read 0 (8 bytes)
      release F4
    pending 0
    "\027[57376u":
    read 0 (8 bytes)
      press F13
    pending 0
    "\027[57441;2u":
    read 0 (10 bytes)
      press key57441+shift
    pending 0
    "\027[0;;1087:1088u":
    read 0 (15 bytes)
      text U+043F,U+0440
    pending 0
    "\027[0u":
    read 0 (4 bytes)
    pending 0
    |}]

let%expect_test "replies" =
  List.iter
    (fun s ->
      Printf.printf "%S:\n" s;
      reads [ s ])
    [
      "\027[?0u";
      "\027[?31u";
      "\027[?62;22c";
      "\027[?62c\027[?1;2u";
      "\027[24;80R";
      "\027[1;5R";
      "\027[?1049h";
    ];
  [%expect
    {|
    "\027[?0u":
    read 0 (5 bytes)
      kitty flags 0
    pending 0
    "\027[?31u":
    read 0 (6 bytes)
      kitty flags 31
    pending 0
    "\027[?62;22c":
    read 0 (9 bytes)
      attributes 62;22
    pending 0
    "\027[?62c\027[?1;2u":
    read 0 (13 bytes)
      attributes 62
      kitty flags 1
    pending 0
    "\027[24;80R":
    read 0 (8 bytes)
      cursor 24;80
    pending 0
    "\027[1;5R":
    read 0 (6 bytes)
      press F3+ctrl
    pending 0
    "\027[?1049h":
    read 0 (8 bytes)
    pending 0
    |}]

let%expect_test "split" =
  reads [ "\027"; "["; "1;"; "1:3"; "A" ];
  reads [ "\xd0"; "\x96" ];
  reads [ "\027[97;"; "5u\027[1;1"; ":3Aq" ];
  reads [ "\027[?0u"; "\027[?6"; "2c" ];
  [%expect
    {|
    read 0 (1 bytes)
    read 1 (1 bytes)
    read 2 (2 bytes)
    read 3 (3 bytes)
    read 4 (1 bytes)
      release Up
    pending 0
    read 0 (1 bytes)
    read 1 (1 bytes)
      press U+0416 text=U+0416
    pending 0
    read 0 (5 bytes)
    read 1 (7 bytes)
      press a+ctrl
    read 2 (4 bytes)
      release Up
      press q text=U+0071
    pending 0
    read 0 (5 bytes)
      kitty flags 0
    read 1 (4 bytes)
    read 2 (2 bytes)
      attributes 62
    pending 0
    |}]

let%expect_test "esc" =
  let p = P.create ~esc_timeout:0.025 () in
  show (P.feed p ~now:1. "\027");
  show (P.flush p ~now:1.01);
  print_endline "before the timeout";
  Printf.printf "deadline %.3f\n" (Option.get (P.deadline p));
  show (P.flush p ~now:1.03);
  Printf.printf "pending %d\n" (P.pending p);
  (* a sequence that never ends: Esc, then its bytes as typed *)
  show (P.feed p ~now:2. "\027[1");
  show (P.flush p ~now:2.1);
  Printf.printf "pending %d\n" (P.pending p);
  (* the next byte completes a held Esc as Alt *)
  show (P.feed p ~now:3. "\027");
  show (P.feed p ~now:3.001 "q");
  [%expect
    {|
    before the timeout
    deadline 1.025
      press Escape
    pending 0
      press Escape
      press [ text=U+005B
      press 1 text=U+0031
    pending 0
      press q+alt text=U+0071
    |}]
