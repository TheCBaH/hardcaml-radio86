(* The plan MAME's driver reads and the checks of what it leaves, over runs written here: the
   bitmaps are drawn from the font, so only names and verdicts are printed. *)

open Rk86

let parse text = match Case.parse text with Ok c -> c | Error e -> failwith e

let%expect_test "mame_plan" =
  let case = parse "key G\nkey ruslat 90\nkey enter stamp 4 200\ncheckpoint 6000\n" in
  print_string (Mame.plan ~name:"p" ~ram:"p.ram-in" case);
  [%expect
    {|
    case p
    ram p.ram-in
    gap 71112
    checkpoint 6000
    press G 4 128 71112 124444
    press ruslat 8 128 266668 160000
    press enter 1 4 497780 stamp 4 200
    |}]

(* a stamp key that is not the last *)
let%expect_test "stamp_key_last" =
  (match Case.parse "key enter stamp 2 200\nkey G\n" with
  | Ok _ -> print_endline "accepted"
  | Error e -> print_endline e);
  [%expect {| only the last key is held until a stamp |}]

let cell_columns = 78
let blank = String.make (Mame.width * Mame.height * 4) '\000'

(* [code] drawn in the cell at [column] and [row] *)
let draw pixels ~column ~row code =
  let pixels = Bytes.of_string pixels in
  Array.iteri
    (fun line dots ->
      for dot = 0 to Glyph.width - 1 do
        if dots land (1 lsl (Glyph.width - 1 - dot)) <> 0 then
          Bytes.set_int32_le pixels
            (((((row * 10) + line) * Mame.width) + (column * Glyph.width) + dot) * 4)
            0xffa0a0a0l
      done)
    (Glyph.render ~params:Mame.params code);
  Bytes.to_string pixels

let stamped value =
  let digit n = Char.code "0123456789ABCDEF".[n] in
  draw (draw blank ~column:70 ~row:0 (digit (value / 16))) ~column:71 ~row:0 (digit (value mod 16))

let ram_with ?(cursor = 0x76d0 + (3 * cell_columns) + 4) () =
  let ram = Bytes.make Ram.words '\000' in
  Bytes.set_uint16_le ram 0x7600 cursor;
  Bytes.set_uint8 ram 0x7000 0x5a;
  Bytes.to_string ram

let verdicts checks =
  List.iter
    (fun (c : Mame.check) ->
      match c.verdict with Ok () -> () | Error e -> Printf.printf "%s: %s\n" c.name e)
    checks;
  if List.for_all (fun (c : Mame.check) -> Result.is_ok c.verdict) checks then
    Printf.printf "%d checks ok\n" (List.length checks)

let run ?(ram = ram_with ()) ?sel ?prev ~case label lines =
  let case = parse case in
  Printf.printf "%s: " label;
  verdicts (Mame.check ~case ~events:(Mame.events (String.concat "\n" lines)) ~ram ~sel ~prev)

let geometry = "geometry 468 300 50.013 6.45e-05 0.019995"

let stock_lines ?(extra = []) () =
  [ geometry; "mark f836 10"; "mark prompt 2096971"; "mark fe63 2112963" ]
  @ extra
  @ [ "cutoff 2137202"; "selected 62 2168347"; "done ok" ]

let prompt_bitmap = draw blank ~column:4 ~row:3 (Char.code '>')

let%expect_test "stock_checks" =
  let case = "key M\nkey 7\nexpect 7000 5a\ncheckpoint prompt\n" in
  let sel = prompt_bitmap in
  run ~case ~sel "good" (stock_lines ());
  run ~case ~sel "two f836" (stock_lines ~extra:[ "mark f836 11" ] ());
  run ~case ~sel "fe63 first"
    [
      geometry;
      "mark f836 10";
      "mark fe63 4";
      "mark prompt 5";
      "cutoff 6";
      "selected 7 8";
      "done ok";
    ];
  run ~case ~sel "timeout" (stock_lines () @ [ "timeout prompt 5" ]);
  run ~case ~sel:blank "blank prompt row" (stock_lines ());
  run ~case ~sel "no RAM" ~ram:(String.make Ram.words '\000') (stock_lines ());
  run ~case ~sel "cursor off the screen" ~ram:(ram_with ~cursor:0x7000 ()) (stock_lines ());
  run ~case ~sel "short RAM" ~ram:"" (stock_lines ());
  run ~case ~sel "early field"
    [
      geometry;
      "mark f836 10";
      "mark prompt 2";
      "mark fe63 3";
      "cutoff 9";
      "selected 1 8";
      "done ok";
    ];
  [%expect
    {|
    good: 9 checks ok
    two f836: f836_mark: 2 f836 marks, not 1
    fe63 first: prompt_marks: an fe63 mark before the prompt
    timeout: run: timed out waiting for prompt
    blank prompt row: prompt_row: the cursor's row is blank
    no RAM: cursor_variables: the cursor variables are zero
    expect: RAM at 7000
    prompt_row: the cursor is off the screen
    cursor off the screen: prompt_row: the cursor is off the screen
    short RAM: ram_size: the RAM file is not 32 KiB
    early field: after_cutoff: the selected field begins before the cutoff
    |}]

let%expect_test "key_held_at_checkpoint" =
  let case = "key .  120\ncheckpoint prompt\n" in
  let sel = prompt_bitmap in
  let up at = [ Printf.sprintf "key up . %d" at ] in
  run ~case ~sel "held" (stock_lines ~extra:(up 2200000) ());
  run ~case ~sel "up before" (stock_lines ~extra:(up 2100000) ());
  run ~case ~sel "never up" (stock_lines ());
  [%expect
    {|
    held: 10 checks ok
    up before: key_held_at_checkpoint: the last key was up at the checkpoint
    never up: key_held_at_checkpoint: the last key was never let go
    |}]

let stamp_lines ?(counter = 2) ?(late = []) () =
  [
    geometry;
    "mark f836 10";
    "mark entry 1318022";
    "counter 0 1318039";
    "cell 30486 0 1318052";
    "cell 30487 0 1318065";
    "counter 1 1349812";
    "cell 30486 48 1349904";
    "cell 30487 49 1349980";
    "counter 2 1385359";
    "cell 30486 48 1385451";
    "cell 30487 50 1385527";
  ]
  @ late
  @ [
      "cutoff 1385559";
      "selected 40 1386320";
      Printf.sprintf "frame 40 1386320 %d" counter;
      "counter 3 1420906";
      "cell 30486 48 1420998";
      "cell 30487 51 1421074";
      "done ok";
    ]

let%expect_test "stamp_checks" =
  let case = "key enter stamp 2 200\ncheckpoint 6000\n" in
  let sel = stamped 2 and prev = stamped 1 in
  run ~case ~sel ~prev "good" (stamp_lines ());
  run ~case ~sel:(stamped 3) ~prev "sel is 3" (stamp_lines ());
  run ~case ~sel ~prev:(stamped 2) "same field twice" (stamp_lines ());
  run ~case ~sel:(stamped 3) ~prev:(stamped 2) "counter is 2" (stamp_lines ());
  run ~case ~sel ~prev "counter at the retrace is 3" (stamp_lines ~counter:3 ());
  run ~case ~sel:blank ~prev "no stamp" (stamp_lines ());
  (* a byte written a little before its retrace, in the last row, and one after it *)
  run ~case ~sel ~prev "late byte" (stamp_lines ~late:[ "cell 30487 50 1386330" ] ());
  run ~case ~sel ~prev "byte in the row before"
    (List.map
       (fun l -> if l = "cell 30487 50 1385527" then "cell 30487 50 1384000" else l)
       (stamp_lines ()));
  run ~case ~sel ~prev "one byte only"
    (List.filter (fun l -> l <> "cell 30487 49 1349980") (stamp_lines ()));
  [%expect
    {|
    good: 10 checks ok
    sel is 3: stamp_selected: stamps 3 (field before 1), counter 2, expected 2
    same field twice: stamp_selected: stamps 2 (field before 2), counter 2, expected 2
    counter is 2: stamp_selected: stamps 3 (field before 2), counter 2, expected 2
    counter at the retrace is 3: stamp_selected: stamps 2 (field before 1), counter 3, expected 2
    no stamp: stamp_selected: no stamp could be read
    late byte: stamp_write_before_prefetch: counter 2: a stamp byte outside the last row
    byte in the row before: stamp_write_before_prefetch: counter 2: a stamp byte outside the last row
    one byte only: stamp_write_before_prefetch: counter 1: 1 stamp bytes written
    |}]

let%expect_test "stamp_decoding" =
  let all = List.for_all (fun v -> Mame.stamp (stamped v) = Some v) (List.init 256 Fun.id) in
  Printf.printf "%b %b\n" all (Mame.stamp blank = None);
  [%expect {| true true |}]

(* every case file parses, and its keys are all of the keyboard *)
let%expect_test "cases_parse" =
  Sys.readdir "../cases" |> Array.to_list |> List.sort compare
  |> List.iter (fun file ->
      let case =
        parse (In_channel.with_open_bin (Filename.concat "../cases" file) In_channel.input_all)
      in
      let plan = Mame.plan ~name:"x" ~ram:"x" case in
      Printf.printf "%s: %d keys, %d plan lines\n" file (List.length case.keys)
        (List.length (String.split_on_char '\n' (String.trim plan))));
  [%expect
    {|
    boot.case: 0 keys, 4 plan lines
    go_break.case: 5 keys, 9 plan lines
    modify.case: 10 keys, 14 plan lines
    modify_long.case: 10 keys, 14 plan lines
    stamp_boot.case: 6 keys, 10 plan lines
    stamp_long.case: 6 keys, 10 plan lines
    |}]
