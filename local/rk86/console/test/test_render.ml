(* The reduction of scans to cells (design 6) and the drawing of cells, on synthetic scans. *)
module Clock = Rk86_clock
open Rk86_console_lib
module Events = Rk86_observe.Events
module Raster = Rk86_observe.Raster

let scan ?(char = 0x41) ?(vsp = false) ?(lten = false) ?(rvv = false) ?(hlgt = false)
    ?(cursor = false) ~row ~line ~column () : Events.scan =
  {
    cycle = Clock.zero;
    field = Some 1;
    row = Some row;
    line = Some line;
    column = Some column;
    char = Some char;
    attr = None;
    vsp = Some vsp;
    lten = Some lten;
    rvv = Some rvv;
    hlgt = Some hlgt;
    cursor = Some cursor;
  }

let frame ?(complete = true) ~rows ~lines ~columns f : Raster.frame =
  {
    field = Some 1;
    first = Clock.zero;
    cycle = Clock.zero;
    rows;
    lines;
    columns;
    complete;
    scans =
      Array.init
        (rows * lines * columns)
        (fun i ->
          let column = i mod columns
          and line = i / columns mod lines
          and row = i / (columns * lines) in
          Some (f ~row ~line ~column));
  }

let describe (g : Cells.t) =
  for r = 0 to g.rows - 1 do
    for c = 0 to g.columns - 1 do
      let k = Cells.cell g ~row:r ~column:c in
      Printf.printf "%d,%d %s%s%s%s%s\n" r c (Glyphs.of_code k.code)
        (if k.blank then " blank" else "")
        (if k.reverse then " reverse" else "")
        (if k.underline then " underline" else "")
        (if k.highlight then " highlight" else "")
    done
  done;
  match g.cursor with
  | Some (r, c) -> Printf.printf "cursor %d,%d\n" r c
  | None -> print_endline "no cursor"

let cells f = match Cells.of_frame f with Some g -> g | None -> failwith "incomplete"

let%expect_test "blanked edge lines" =
  (* 8 lines: the CRTC blanks the first and the last *)
  let edges l = l = 0 || l = 7 in
  let f ~row ~line ~column =
    match column with
    | 0 -> scan ~row ~line ~column ~vsp:(edges line) ()
    | 1 -> scan ~row ~line ~column ~vsp:true ()
    | 2 -> scan ~row ~line ~column ~vsp:(line <> 3) ()
    | _ -> scan ~row ~line ~column ~vsp:(not (edges line)) ()
  in
  describe (cells (frame ~rows:1 ~lines:8 ~columns:4 f));
  [%expect {|
    0,0 A
    0,1 A blank
    0,2 A
    0,3 A blank
    no cursor
    |}]

let%expect_test "a cell of two lines" =
  let f ~row ~line ~column =
    scan ~row ~line ~column ~vsp:(column = 1 || (column = 0 && line = 0)) ()
  in
  describe (cells (frame ~rows:1 ~lines:2 ~columns:2 f));
  let f ~row ~line ~column = scan ~row ~line ~column ~vsp:(line = 0) () in
  describe (cells (frame ~rows:1 ~lines:1 ~columns:1 f));
  [%expect {|
    0,0 A
    0,1 A blank
    no cursor
    0,0 A blank
    no cursor
    |}]

let%expect_test "the cursor" =
  (* an underline cursor: one line, lit by lten, on the last line *)
  let f ~row ~line ~column =
    let on = column = 1 && line = 7 in
    scan ~row ~line ~column ~vsp:(line = 0 || line = 7) ~lten:on ~cursor:on ()
  in
  describe (cells (frame ~rows:1 ~lines:8 ~columns:3 f));
  (* a block cursor inverts the cell: on a reverse cell it shows normal video, on a normal one reverse *)
  let f ~row ~line ~column = scan ~row ~line ~column ~rvv:(column = 1) ~cursor:(column <= 1) () in
  describe (cells (frame ~rows:1 ~lines:8 ~columns:3 f));
  (* the same cells with no cursor *)
  let f ~row ~line ~column = scan ~row ~line ~column ~rvv:(column = 0) () in
  describe (cells (frame ~rows:1 ~lines:8 ~columns:2 f));
  [%expect
    {|
    0,0 A
    0,1 A underline
    0,2 A
    cursor 0,1
    0,0 A
    0,1 A reverse
    0,2 A
    cursor 0,0
    0,0 A reverse
    0,1 A
    no cursor
    |}]

let%expect_test "reverse by majority of the interior" =
  List.iter
    (fun n ->
      (* the edge lines are no part of it: rvv on all of them changes nothing *)
      let f ~row ~line ~column =
        scan ~row ~line ~column ~rvv:(line = 0 || line = 7 || (line >= 1 && line <= n)) ()
      in
      Printf.printf "%d of 6: " n;
      let g = cells (frame ~rows:1 ~lines:8 ~columns:1 f) in
      print_endline (if (Cells.cell g ~row:0 ~column:0).reverse then "reverse" else "normal"))
    [ 0; 2; 3; 4; 6 ];
  [%expect
    {|
    0 of 6: normal
    2 of 6: normal
    3 of 6: normal
    4 of 6: reverse
    6 of 6: reverse
    |}]

let%expect_test "underline and highlight on any line" =
  let f ~row ~line ~column =
    scan ~row ~line ~column ~lten:(column = 0 && line = 7) ~hlgt:(column = 1 && line = 0) ()
  in
  describe (cells (frame ~rows:1 ~lines:8 ~columns:3 f));
  [%expect {|
    0,0 A underline
    0,1 A highlight
    0,2 A
    no cursor
    |}]

let%expect_test "incomplete frames and glyphs" =
  Printf.printf "incomplete: %b\n"
    (Cells.of_frame
       (frame ~complete:false ~rows:1 ~lines:1 ~columns:1 (fun ~row ~line ~column ->
            scan ~row ~line ~column ()))
    = None);
  List.iter
    (fun c -> Printf.printf "%s " (Glyphs.of_code c))
    [
      Some 0;
      Some 1;
      Some 0x1f;
      Some 0x20;
      Some 0x41;
      Some 0x5a;
      Some 0x60;
      Some 0x7f;
      Some 0x90;
      None;
    ];
  print_newline ();
  [%expect {|
    incomplete: true
      ▘     A Z Ю █ ? ~
    |}]

(* a grid of text, every cell plain *)
let plain code : Cells.cell =
  { code = Some code; blank = false; reverse = false; underline = false; highlight = false }

let grid ?cursor rows : Cells.t =
  let columns = String.length (List.hd rows) in
  {
    rows = List.length rows;
    columns;
    cells =
      Array.of_list
        (List.concat_map (fun r -> List.init columns (fun c -> plain (Char.code r.[c]))) rows);
    cursor;
  }

let update (g : Cells.t) ~row ~column f =
  let cells = Array.copy g.cells in
  let i = (row * g.columns) + column in
  cells.(i) <- f cells.(i);
  { g with cells }

let draw ?(rows = 5) ?(columns = 8) ?(status = "") (s, g) =
  let s, out = Screen.draw s ~rows ~columns ~status g in
  Printf.printf "%S\n" out;
  s

let%expect_test "drawing by diff" =
  let g = grid [ "ABCDEF"; "GHIJKL" ] in
  let s = draw ~status:"run" (Screen.create (), g) in
  print_endline "same frame:";
  let s = draw ~status:"run" (s, g) in
  print_endline "a cell blanked (vsp, blink off):";
  let g1 = update g ~row:0 ~column:2 (fun c -> { c with blank = true }) in
  let s = draw ~status:"run" (s, g1) in
  print_endline "and back, with a neighbour underlined, one run:";
  let g2 = update g ~row:0 ~column:3 (fun c -> { c with underline = true }) in
  let s = draw ~status:"run" (s, g2) in
  print_endline "reverse and highlight, two runs on a row:";
  let g3 =
    update
      (update g2 ~row:1 ~column:0 (fun c -> { c with reverse = true }))
      ~row:1 ~column:4
      (fun c -> { c with highlight = true })
  in
  let s = draw ~status:"run" (s, g3) in
  print_endline "a changed code, and the status:";
  let g4 = update g3 ~row:1 ~column:1 (fun c -> { c with code = Some (Char.code 'Z') }) in
  let s = draw ~status:"paused" (s, g4) in
  print_endline "the cursor, by itself and then gone:";
  let s = draw ~status:"paused" (s, { g4 with cursor = Some (1, 2) }) in
  let s = draw ~status:"paused" (s, g4) in
  print_endline "a blank cell with underline and reverse:";
  let g5 =
    update g4 ~row:0 ~column:0 (fun c -> { c with blank = true; underline = true; reverse = true })
  in
  let s = draw ~status:"paused" (s, g5) in
  print_endline "a new size, then forgotten:";
  let s = draw ~rows:6 ~status:"paused" (s, g5) in
  ignore (draw ~rows:6 ~status:"paused" (Screen.forget s, g5));
  [%expect
    {|
    "\027[0m\027[2J\027[1;1H\027[0mABCDEF\027[2;1HGHIJKL\027[0m\027[5;1H\027[0;7mrun     \027[0m\027[?25l"
    same frame:
    ""
    a cell blanked (vsp, blink off):
    "\027[1;3H\027[0m \027[0m\027[?25l"
    and back, with a neighbour underlined, one run:
    "\027[1;3H\027[0mC\027[0;4mD\027[0m\027[?25l"
    reverse and highlight, two runs on a row:
    "\027[2;1H\027[0;7mG\027[2;5H\027[0;1mK\027[0m\027[?25l"
    a changed code, and the status:
    "\027[2;2H\027[0mZ\027[0m\027[5;1H\027[0;7mpaused  \027[0m\027[?25l"
    the cursor, by itself and then gone:
    "\027[2;3H\027[?25h"
    "\027[?25l"
    a blank cell with underline and reverse:
    "\027[1;1H\027[0;7;4m \027[0m\027[?25l"
    a new size, then forgotten:
    "\027[0m\027[2J\027[1;1H\027[0;7;4m \027[0mBC\027[0;4mD\027[0mEF\027[2;1H\027[0;7mG\027[0mZIJ\027[0;1mK\027[0mL\027[0m\027[6;1H\027[0;7mpaused  \027[0m\027[?25l"
    "\027[0m\027[2J\027[1;1H\027[0;7;4m \027[0mBC\027[0;4mD\027[0mEF\027[2;1H\027[0;7mG\027[0mZIJ\027[0;1mK\027[0mL\027[0m\027[6;1H\027[0;7mpaused  \027[0m\027[?25l"
    |}]

let%expect_test "a terminal smaller than the frame" =
  let g = grid [ "ABCDEF"; "GHIJKL"; "MNOPQR" ] in
  let s = draw ~rows:3 ~columns:4 ~status:"x" (Screen.create (), g) in
  print_endline "the cursor out of view:";
  ignore (draw ~rows:3 ~columns:4 ~status:"x" (s, { g with cursor = Some (2, 5) }));
  let rows, columns = Screen.area ~rows:30 ~columns:100 g in
  Printf.printf "fits: %dx%d\n" columns rows;
  [%expect
    {|
    "\027[0m\027[2J\027[1;1H\027[0mABCD\027[2;1HGHIJ\027[0m\027[3;1H\027[0;7mcrop\027[0m\027[?25l"
    the cursor out of view:
    ""
    fits: 6x3
    |}]
