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
    stamp 4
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

let run ?(ram = ram_with ()) ?sel ?prev ?alt ~case label lines =
  let case = parse case in
  Printf.printf "%s: " label;
  verdicts (Mame.check ~case ~events:(Mame.events (String.concat "\n" lines)) ~ram ~sel ~prev ~alt)

let geometry = "geometry 468 300 50.013 6.45e-05 0.019995"

let stock_lines ?(extra = []) () =
  [ geometry; "mark f836 10"; "mark prompt 2096971"; "mark fe63 2112963" ]
  @ extra
  @ [ "cutoff 2137202"; "selected 62 2168347"; "done ok" ]

let prompt_bitmap = draw blank ~column:4 ~row:3 (Char.code '>')

(* the cursor's underline, lit on line 9 of the cell of the cursor in [ram_with] *)
let underlined pixels =
  let pixels = Bytes.of_string pixels in
  for dot = 0 to Glyph.width - 1 do
    Bytes.set_int32_le pixels
      (((((3 * 10) + 9) * Mame.width) + (4 * Glyph.width) + dot) * 4)
      0xffa0a0a0l
  done;
  Bytes.to_string pixels

let prompt_alt = underlined prompt_bitmap

let%expect_test "stock_checks" =
  let case = "key M\nkey 7\nexpect 7000 5a\ncheckpoint prompt\n" in
  let sel = prompt_bitmap and alt = prompt_alt in
  let run = run ~alt in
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
    good: 11 checks ok
    two f836: f836_mark: 2 f836 marks, not 1
    fe63 first: prompt_marks: an fe63 mark before the prompt
    timeout: run: timed out waiting for prompt
    blank prompt row: prompt_row: the cursor's row is blank
    glyph_prompt_both_phases: the grids of the two phases differ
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
    held: glyph_prompt_both_phases: no second bitmap
    up before: glyph_prompt_both_phases: no second bitmap
    key_held_at_checkpoint: the last key was up at the checkpoint
    never up: glyph_prompt_both_phases: no second bitmap
    key_held_at_checkpoint: the last key was never let go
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
    good: 11 checks ok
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
  Sys.readdir "../cases" |> Array.to_list
  |> List.filter (fun f -> Filename.check_suffix f ".case")
  |> List.sort compare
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
    dump_rom.case: 11 keys, 15 plan lines
    dump_synthetic.case: 11 keys, 15 plan lines
    go_break.case: 5 keys, 9 plan lines
    go_prompt.case: 3 keys, 7 plan lines
    modify.case: 10 keys, 14 plan lines
    modify_long.case: 10 keys, 14 plan lines
    settle_after_late_write.case: 6 keys, 12 plan lines
    stamp_boot.case: 6 keys, 11 plan lines
    stamp_long.case: 6 keys, 11 plan lines
    tetris1.case: 3 keys, 10 plan lines
    xonix.case: 3 keys, 10 plan lines
    |}]

(* the bitmaps of the cursor on and off, and the verdict on each way of getting them wrong *)
let%expect_test "glyph_prompt_both_phases" =
  let case = "key M\ncheckpoint prompt\n" in
  let phases sel alt =
    let checks =
      Mame.check ~case:(parse case)
        ~events:(Mame.events (String.concat "\n" (stock_lines ())))
        ~ram:(ram_with ()) ~sel:(Some sel) ~prev:None ~alt:(Some alt)
    in
    List.iter
      (fun (c : Mame.check) ->
        if c.name = "glyph_prompt_both_phases" then
          print_endline (match c.verdict with Ok () -> "ok" | Error e -> e))
      checks
  in
  phases prompt_bitmap prompt_alt;
  phases prompt_alt prompt_bitmap;
  phases prompt_bitmap prompt_bitmap;
  phases prompt_bitmap (draw prompt_alt ~column:9 ~row:9 (Char.code 'A'));
  [%expect
    {|
    ok
    ok
    the cursor shows the same in both
    the grids of the two phases differ
    |}]

let%expect_test "glyph_classes" =
  let classes = Glyph.classes ~params:Mame.params in
  let blank_like = List.filter (fun c -> classes.(c) = classes.(0x20)) (List.init 128 Fun.id) in
  Printf.printf "%d classes, %d codes look like a space, a class is its lowest code: %b\n"
    (List.length (List.sort_uniq compare (Array.to_list classes)))
    (List.length blank_like)
    (Array.for_all
       (fun c -> classes.(c) = c)
       (Array.of_list (List.sort_uniq compare (Array.to_list classes))));
  (* the hex digits are all of different classes *)
  let digits =
    List.map (fun d -> classes.(Char.code "0123456789ABCDEF".[d])) (List.init 16 Fun.id)
  in
  Printf.printf "digits distinct: %b\n" (List.length (List.sort_uniq compare digits) = 16);
  [%expect
    {|
    108 classes, 10 codes look like a space, a class is its lowest code: true
    digits distinct: true
    |}]

(* a bitmap of known codes reads back as the classes of those codes, the cursor's underline aside, and
   a changed dot is a cell of no glyph *)
let%expect_test "grid_of_a_bitmap" =
  let classes = Glyph.classes ~params:Mame.params in
  let drawn =
    List.fold_left
      (fun p (column, row, code) -> draw p ~column ~row code)
      blank
      [ (0, 0, 0x41); (77, 29, 0x7f); (5, 5, 0x30); (6, 5, 0x20) ]
  in
  let g = Mame.grid drawn in
  let at ~row ~column = Grid.get g ~row ~column in
  Printf.printf "cells %b %b %b %b, blank elsewhere %b\n"
    (at ~row:0 ~column:0 = classes.(0x41))
    (at ~row:29 ~column:77 = classes.(0x7f))
    (at ~row:5 ~column:5 = classes.(0x30))
    (at ~row:5 ~column:6 = classes.(0x20))
    (at ~row:10 ~column:10 = classes.(0x20));
  (* the underline of the cursor, on line 9 *)
  let with_underline = underlined (draw blank ~column:4 ~row:3 0x30) in
  Printf.printf "underline: cursor there %b, elsewhere %b\n"
    (Grid.get (Mame.grid ~cursor:(3, 4) with_underline) ~row:3 ~column:4 = classes.(0x30))
    (Grid.get (Mame.grid with_underline) ~row:3 ~column:4 = Grid.unmatched);
  let flipped = Bytes.of_string drawn in
  Bytes.set_int32_le flipped (((20 * Mame.width) + 20) * 4) 0xffa0a0a0l;
  Printf.printf "a lone dot: %b\n"
    (Grid.get (Mame.grid (Bytes.to_string flipped)) ~row:2 ~column:3 = Grid.unmatched);
  Printf.printf "round trip: %b\n" (Grid.of_string (Grid.to_string g) = Some g);
  [%expect
    {|
    cells true true true true, blank elsewhere true
    underline: cursor there true, elsewhere true
    a lone dot: true
    round trip: true
    |}]

(* the late write: its scan line (ten of vertical blanking come first), and the cell that the field
   before the selected one lacks *)
let%expect_test "late_checks" =
  let case = parse "key enter\ncheckpoint 6000\ncutoff write 7b76\nstamp 4\n" in
  let cell = 0x7b76 - 0x76d0 in
  let row = cell / Grid.columns and column = cell mod Grid.columns in
  let shown value ~with_cell =
    let g = stamped value in
    if with_cell then draw g ~column ~row (Char.code 'X') else g
  in
  let period = 0.019995 *. Mame.clock and scan_line = 6.45e-05 *. Mame.clock in
  (* a retrace at 40 periods, the write [lines] lines after it *)
  let run label ~lines ~data ~sel ~prev =
    let at = int_of_float ((40. *. period) +. (float_of_int (lines + 10) *. scan_line)) in
    let lines =
      [
        geometry;
        "mark f836 10";
        "mark entry 100";
        "counter 0 110";
        "cell 30486 0 120";
        "cell 30487 0 130";
        "counter 3 1000";
        "cell 30486 48 1100";
        "cell 30487 51 1200";
        Printf.sprintf "late 31606 %d %d" data at;
        Printf.sprintf "cutoff %d" at;
        Printf.sprintf "selected 42 %d" (int_of_float (41. *. period));
        "frame 42 1 4";
        "done ok";
      ]
    in
    Printf.printf "%s: " label;
    let checks =
      Mame.check ~case
        ~events:(Mame.events (String.concat "\n" lines))
        ~ram:(ram_with ()) ~sel:(Some sel) ~prev:(Some prev) ~alt:None
    in
    List.iter
      (fun (c : Mame.check) ->
        if c.name = "late_write_after_row16" || c.name = "late_cell" then
          Printf.printf "%s %s; " c.name (match c.verdict with Ok () -> "ok" | Error e -> e))
      checks;
    print_newline ()
  in
  let sel = shown 4 ~with_cell:true and prev = shown 3 ~with_cell:false in
  run "good" ~lines:200 ~data:0x58 ~sel ~prev;
  run "row 15 still being fetched" ~lines:150 ~data:0x58 ~sel ~prev;
  run "in the retrace after the field" ~lines:302 ~data:0x58 ~sel ~prev;
  run "the cell in both" ~lines:200 ~data:0x58 ~sel ~prev:(shown 3 ~with_cell:true);
  run "the cell in neither" ~lines:200 ~data:0x58 ~sel:(shown 4 ~with_cell:false) ~prev;
  [%expect
    {|
    good: late_write_after_row16 ok; late_cell ok;
    row 15 still being fetched: late_write_after_row16 the write is at scan line 150; late_cell ok;
    in the retrace after the field: late_write_after_row16 the write is at scan line -8; late_cell ok;
    the cell in both: late_write_after_row16 ok; late_cell the cell is not in the selected field alone;
    the cell in neither: late_write_after_row16 ok; late_cell the cell is not in the selected field alone;
    |}]

let%expect_test "case_stamp_and_cutoff" =
  let case = parse "key G\nkey enter stamp 4 200\ncheckpoint 6000\ncutoff write 7b76\nstamp 5\n" in
  Printf.printf "stamp %s, cutoff %s\n"
    (match Case.stamp case with Some k -> string_of_int k | None -> "none")
    (match case.cutoff with Write a -> Printf.sprintf "write %04x" a | Release -> "release");
  List.iter
    (fun text ->
      match Case.parse text with Ok _ -> print_endline "accepted" | Error e -> print_endline e)
    [ "stamp 1\n"; "stamp 256\n"; "cutoff write 8000\n"; "cutoff 7000\n"; "key enter stamp 1 5\n" ];
  [%expect
    {|
    stamp 5, cutoff write 7b76
    line 1: a stamp is 2 to 255
    line 1: a stamp is 2 to 255
    line 1: "8000" is not a hex number up to 7fff
    line 1: not a statement
    line 1: stamp takes a field count of at least 2 and a delay in clocks
    |}]

let%expect_test "grid_stamp" =
  let read v = Grid.stamp ~params:Mame.params (Mame.grid (stamped v)) in
  Printf.printf "%b %b\n"
    (List.for_all (fun v -> read v = Some v) (List.init 256 Fun.id))
    (Grid.stamp ~params:Mame.params (Mame.grid blank) = None);
  [%expect {| true true |}]
