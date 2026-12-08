(* The key map against the monitor's own decoding. The ROM's code tables are read at test time; only
   verdicts are printed. *)
open Rk86_console_lib
module P = Term.Parser
module K = Keymap

let monitor_byte addr = Char.code Rk86.Roms.monitor.[addr - 0xf800]
let address name = Option.get (Rk86_observe.Labels.address name)

let position name =
  match Rk86.Keyboard.find name with Some (Matrix n) -> (n / 8, n mod 8) | _ -> failwith name

(* what entry_scan_kbd returns for a key of the matrix, with LAT: the tables of lines 0 and 1, and for
   the others the code by position with the rules of SS (the digits and punctuation change their 10h
   bit, a letter its 20h) and of US (a letter becomes a control code) *)
let decode ~line ~row ~shift ~ctrl =
  if line = 0 then monitor_byte (address "TABLE_COLUMN_0" + row)
  else if line = 1 then monitor_byte (address "TABLE_COLUMN_1" + row)
  else
    let code = 0x20 + (8 * line) + row in
    if code = 0x5f then 0x20
    else if code >= 0x40 then
      if ctrl then code land 0x1f else if shift then code lxor 0x20 else code
    else
      let l = if shift then code land 0x2f else code in
      if l land 0xf >= 0xc then l lxor 0x10 else l

let decoded (k : Inject.key) =
  match k.key with
  | Matrix n -> decode ~line:(n / 8) ~row:(n mod 8) ~shift:k.shift ~ctrl:k.ctrl
  | Modifier _ -> -1

let verdict what ok = Printf.printf "%s: %s\n" what (if ok then "ok" else "FAILED")

let%expect_test "table" =
  (* Latin letters are capitals on the machine *)
  let bad =
    List.filter
      (fun (c, k) -> decoded k <> if c >= Char.code 'a' && c <= Char.code 'z' then c - 32 else c)
      K.printable
  in
  verdict "every printable entry decodes to its character" (bad = []);
  List.iter (fun (c, _) -> Printf.printf "wrong: %C\n" (Char.chr c)) bad;
  let missing = ref [] in
  for line = 2 to 7 do
    for row = 0 to 7 do
      List.iter
        (fun shift ->
          let d = decode ~line ~row ~shift ~ctrl:false in
          if d < 0x60 && K.key_of_char d = None then missing := d :: !missing)
        [ false; true ]
    done
  done;
  verdict "every Latin code of the matrix has a character" (!missing = []);
  verdict "lowercase is the unshifted Latin key"
    (List.for_all
       (fun c -> K.key_of_char c = K.key_of_char (Char.code (Char.uppercase_ascii (Char.chr c))))
       (List.init 26 (fun i -> Char.code 'a' + i)));
  let none = List.filter (fun c -> K.key_of_char c = None) (List.init 95 (fun i -> 0x20 + i)) in
  Printf.printf "no key: %s\n"
    (String.concat "" (List.map (fun c -> String.make 1 (Char.chr c)) none));
  verdict "the control keys decode to their codes"
    (List.for_all
       (fun (name, code) ->
         let line, row = position name in
         decode ~line ~row ~shift:false ~ctrl:false = code)
       K.control);
  let ctrl_ok =
    List.for_all
      (fun c ->
        let k = Option.get (Rk86.Keyboard.find (String.make 1 c)) in
        match k with
        | Matrix n ->
            decode ~line:(n / 8) ~row:(n mod 8) ~shift:false ~ctrl:true = Char.code c land 0x1f
        | Modifier _ -> false)
      (List.init 31 (fun i -> Char.chr (0x40 + i)))
  in
  verdict "US turns every key of 40h-5Eh into a control code" ctrl_ok;
  [%expect
    {xxx|
    every printable entry decodes to its character: ok
    every Latin code of the matrix has a character: ok
    lowercase is the unshifted Latin key: ok
    no key: _`{|}~
    the control keys decode to their codes: ok
    US turns every key of 40h-5Eh into a control code: ok
    |xxx}]

(* the requests that bytes give a key map, in a fresh parser *)
let outs ?(releases = false) ?(km = None) chunks =
  let p = P.create () in
  let km = ref (match km with Some k -> k | None -> K.create ~releases ()) in
  let acc = ref [] in
  List.iter
    (fun chunk ->
      List.iter
        (fun ev ->
          let k, o = K.feed !km ev in
          km := k;
          acc := !acc @ o)
        (P.feed p ~now:0. chunk))
    chunks;
  (!km, !acc)

let show_out = function
  | K.Request r -> (
      let name k = Inject.name k in
      match r with
      | Tap k -> "tap " ^ name k
      | Press k -> "press " ^ name k
      | Release k -> "release " ^ name k
      | _ -> "other")
  | Command c -> (
      "command "
      ^
      match c with
      | Quit -> "quit"
      | Reset -> "reset"
      | Load -> "load"
      | Speed -> "speed"
      | Save -> "save"
      | Policy -> "policy")
  | Cancelled -> "cancelled"
  | Unsupported s -> "unsupported " ^ s

let show ?releases chunks =
  List.iter (fun o -> print_endline ("  " ^ show_out o)) (snd (outs ?releases chunks))

let%expect_test "legacy" =
  List.iter
    (fun s ->
      Printf.printf "%S:\n" s;
      show [ s ])
    [
      "a";
      "A";
      "z";
      "2";
      "\"";
      "@";
      "?";
      ":";
      "*";
      "[";
      " ";
      "_";
      "~";
      "\xc3\xa9";
      "\r";
      "\n";
      "\t";
      "\127";
      "\027[A";
      "\027[B";
      "\027[C";
      "\027[D";
      "\027[H";
      "\027OP";
      "\027OQ";
      "\027OR";
      "\027OS";
      "\027[15~";
      "\027[17~";
      "\027[18~";
      "\027[19~";
      "\003";
      "\001";
      "\026";
      "\000";
      "\028";
      "\030";
      "\027x";
      "\027[Z";
      "\027";
    ];
  [%expect
    {|
    "a":
      tap A
    "A":
      tap A
    "z":
      tap Z
    "2":
      tap 2
    "\"":
      tap shift+2
    "@":
      tap @
    "?":
      tap shift+/
    ":":
      tap :
    "*":
      tap shift+:
    "[":
      tap [
    " ":
      tap space
    "_":
      unsupported press _ text=U+005F
    "~":
      unsupported press ~ text=U+007E
    "\195\169":
      unsupported press U+00E9 text=U+00E9
    "\r":
      tap enter
    "\n":
      tap lf
    "\t":
      tap tab
    "\127":
      tap bksp
    "\027[A":
      tap up
    "\027[B":
      tap down
    "\027[C":
      tap right
    "\027[D":
      tap left
    "\027[H":
      tap home
    "\027OP":
      tap f1
    "\027OQ":
      tap f2
    "\027OR":
      tap f3
    "\027OS":
      tap f4
    "\027[15~":
      tap f5
    "\027[17~":
      tap clear
    "\027[18~":
      tap ruslat
    "\027[19~":
      unsupported press F8
    "\003":
      tap ctrl+C
    "\001":
      tap ctrl+A
    "\026":
      tap ctrl+Z
    "\000":
      unsupported press U+0020+ctrl
    "\028":
      tap ctrl+\
    "\030":
      tap ctrl+^
    "\027x":
      unsupported press x+alt text=U+0078
    "\027[Z":
      tap tab
    "\027":
    |}]

(* the same key as the terminal reports it in legacy bytes and in each kitty form *)
let%expect_test "legacy and kitty give the same key" =
  let cases =
    [
      ("a", [ "a" ], [ "\027[97;;97u"; "\027[97u" ]);
      ("A", [ "A" ], [ "\027[97;2;65u"; "\027[97:65;2u" ]);
      ("2", [ "2" ], [ "\027[50;;50u"; "\027[50u" ]);
      ("\"", [ "\"" ], [ "\027[50;2;34u"; "\027[50:34;2u"; "\027[50;2u" ]);
      ("@", [ "@" ], [ "\027[50;2;64u"; "\027[50:64;2u"; "\027[64u"; "\027[64;;64u" ]);
      ("?", [ "?" ], [ "\027[47;2;63u"; "\027[47:63;2u"; "\027[47;2u" ]);
      ("space", [ " " ], [ "\027[32;;32u"; "\027[32u" ]);
      ("Enter", [ "\r" ], [ "\027[13u" ]);
      ("Tab", [ "\t" ], [ "\027[9u" ]);
      ("Backspace", [ "\127" ], [ "\027[127u" ]);
      ("Up", [ "\027[A" ], [ "\027[1A"; "\027[1;1A" ]);
      ("F1", [ "\027OP" ], [ "\027[1;1P"; "\027[11~" ]);
      ("F5", [ "\027[15~" ], [ "\027[15;1~" ]);
      ("F7", [ "\027[18~" ], [ "\027[18;1~" ]);
      ("Ctrl-C", [ "\003" ], [ "\027[99;5u" ]);
      ("Ctrl-J", [ "\n" ], [ "\027[106;5u" ]);
    ]
  in
  let first = function K.Request (Tap k | Press k) -> Some (Inject.name k) | _ -> None in
  List.iter
    (fun (name, legacy, kitty) ->
      let l = List.filter_map first (snd (outs legacy)) in
      let same =
        List.for_all
          (fun form -> List.filter_map first (snd (outs ~releases:true [ form ])) = l)
          kitty
      in
      Printf.printf "%s: %s%s\n" name (String.concat "," l) (if same then "" else " DIFFERS"))
    cases;
  [%expect
    {|
    a: A
    A: A
    2: 2
    ": shift+2
    @: @
    ?: shift+/
    space: space
    Enter: enter
    Tab: tab
    Backspace: bksp
    Up: up
    F1: f1
    F5: f5
    F7: ruslat
    Ctrl-C: ctrl+C
    Ctrl-J: lf
    |}]

let%expect_test "kitty releases" =
  let km, o = outs ~releases:true [ "\027[97;2;65u" ] in
  List.iter (fun o -> print_endline (show_out o)) o;
  (* Shift goes up first: the release is of the key chosen at the press *)
  let km, o = outs ~km:(Some km) [ "\027[57441;1:3u"; "\027[97;1:3u" ] in
  List.iter (fun o -> print_endline (show_out o)) o;
  Printf.printf "held: %d\n" (List.length (K.held km));
  let _, o = outs ~km:(Some km) [ "\027[97;1:3u" ] in
  Printf.printf "a release of nothing: %d\n" (List.length o);
  let _, o = outs ~releases:true [ "\027[1;1A\027[1;1:2A\027[1;1:3A" ] in
  List.iter (fun o -> print_endline (show_out o)) o;
  [%expect
    {|
    press A
    release A
    held: 0
    a release of nothing: 0
    press up
    press up
    release up
    |}]

let%expect_test "text only" =
  show ~releases:true [ "\027[0;;1087:97:98u" ];
  show ~releases:true [ "\027[0;;97:98u" ];
  [%expect {|
    unsupported U+043F
    tap A
    tap B
    tap A
    tap B
    |}]

let%expect_test "ctrl-] commands" =
  let both name legacy kitty =
    Printf.printf "%s\n" name;
    show legacy;
    show ~releases:true kitty
  in
  both "quit" [ "\029q" ] [ "\027[93;5u"; "\027[93;5:3u"; "\027[113u"; "\027[113;1:3u" ];
  both "split" [ "\029"; "R" ] [ "\027[93;5u\027[93;5:2u"; "\027[114u" ];
  both "load" [ "\029l" ] [ "\027[93;5u\027[108u" ];
  both "speed" [ "\029s" ] [ "\027[93;5u\027[115u" ];
  both "save" [ "\029w" ] [ "\027[93;5u\027[119u" ];
  both "policy" [ "\029g" ] [ "\027[93;5u\027[103u" ];
  both "literal" [ "\029\029" ] [ "\027[93;5u\027[93;5u" ];
  both "cancelled" [ "\029x" ] [ "\027[93;5u\027[120u" ];
  both "after a command" [ "\029qa" ] [ "\027[93;5u\027[113u\027[97;;97u" ];
  both "shift first" [] [ "\027[93;5u\027[57441;2u\027[113;2u" ];
  [%expect
    {|
    quit
      command quit
      command quit
    split
      command reset
      command reset
    load
      command load
      command load
    speed
      command speed
      command speed
    save
      command save
      command save
    policy
      command policy
      command policy
    literal
      tap ctrl+]
      press ctrl+]
    cancelled
      cancelled
      cancelled
    after a command
      command quit
      tap A
      command quit
      press A
    shift first
      command quit
    |}]

let%expect_test "prefix state and configured keys" =
  let km = K.create ~releases:false () in
  let km, _ = outs ~km:(Some km) [ "\029" ] in
  Printf.printf "prefix: %b\n" (K.prefix km);
  let km, _ = outs ~km:(Some km) [ "q" ] in
  Printf.printf "prefix: %b\n" (K.prefix km);
  let config = { K.clear = P.Char (Char.code '`'); ruslat = P.F 12 } in
  let _, o =
    outs ~km:(Some (K.create ~config ~releases:false ())) [ "`"; "\027[24~"; "\027[17~" ]
  in
  List.iter (fun o -> print_endline (show_out o)) o;
  [%expect
    {|
    prefix: true
    prefix: false
    tap clear
    tap ruslat
    unsupported press F6
    |}]
