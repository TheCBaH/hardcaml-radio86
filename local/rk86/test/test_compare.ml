(* The comparison of a case on the RTL and on MAME, over sides made here: the events as the two runs
   write them, a RAM image, and grids of glyph classes. *)

open Rk86

let classes = Glyph.classes ~params:Mame.params
let parse text = match Case.parse text with Ok c -> c | Error e -> failwith e

(* a screen of spaces with [cells] (row, column, code) *)
let screen cells =
  let g = Grid.make classes.(0x20) in
  List.iter (fun (row, column, code) -> Grid.set g ~row ~column classes.(code)) cells;
  g

let digits v =
  let digit n = Char.code "0123456789ABCDEF".[n] in
  [ (0, 70, digit (v / 16)); (0, 71, digit (v mod 16)) ]

let ram ?(patch = []) () =
  let ram = Bytes.make Ram.words '\000' in
  Bytes.set_uint16_le ram 0x7600 (0x76d0 + (4 * Grid.columns) + 11);
  List.iter (fun (a, v) -> Bytes.set_uint8 ram a v) patch;
  Bytes.to_string ram

let side ?(ram = ram ()) ?(grid = screen []) ?(previous = grid) lines : Compare.side =
  {
    events = Mame.events (String.concat "\n" lines);
    ram;
    selected = Some grid;
    previous = Some previous;
  }

let verdicts (r : Compare.t) =
  match
    List.filter_map
      (fun (c : Mame.check) ->
        match c.verdict with Ok () -> None | Error e -> Some (c.name ^ ": " ^ e))
      r.checks
  with
  | [] -> Printf.printf "%d checks ok\n" (List.length r.checks)
  | l -> List.iter print_endline l

let stock_events = [ "mark f836 10"; "mark getc0 20"; "mark prompt 30"; "mark fe63 40"; "done ok" ]
let rtl_events = stock_events @ [ "odd 0" ]

let%expect_test "compare_stock" =
  let case = parse "key M\nkey enter\ncheckpoint prompt\n" in
  let run label ?(rtl = side rtl_events) ?(mame = side stock_events) () =
    Printf.printf "%s: " label;
    verdicts (Compare.run ~case ~mame ~rtl)
  in
  run "same" ();
  run "marks"
    ~rtl:
      (side
         [ "mark f836 10"; "mark prompt 30"; "mark getc0 20"; "mark fe63 40"; "done ok"; "odd 0" ])
    ();
  run "two f836" ~rtl:(side ("mark f836 12" :: rtl_events)) ();
  run "unfinished"
    ~rtl:(side [ "mark f836 10"; "mark getc0 20"; "mark prompt 30"; "mark fe63 40"; "odd 0" ])
    ();
  run "program RAM" ~rtl:(side ~ram:(ram ~patch:[ (0x7000, 1) ] ()) rtl_events) ();
  run "video RAM" ~rtl:(side ~ram:(ram ~patch:[ (0x7ff3, 1) ] ()) rtl_events) ();
  run "cursor variable" ~rtl:(side ~ram:(ram ~patch:[ (0x7603, 1) ] ()) rtl_events) ();
  run "line buffer" ~mame:(side ~ram:(ram ~patch:[ (0x7640, 1) ] ()) stock_events) ();
  run "stack, scratch of the keys"
    ~rtl:(side ~ram:(ram ~patch:[ (0x7605, 1); (0x7660, 1); (0x76cf, 1) ] ()) rtl_events)
    ();
  run "a glyph" ~rtl:(side ~grid:(screen [ (3, 3, 0x41) ]) rtl_events) ();
  run "attributes" ~rtl:(side (stock_events @ [ "odd 3" ])) ();
  run "no count" ~rtl:(side stock_events) ();
  run "cells not scanned"
    ~rtl:
      {
        (side rtl_events) with
        selected = Some (Array.make (Grid.columns * Grid.rows) Grid.unmatched);
      }
    ();
  [%expect
    {|
    same: 7 checks ok
    marks: marks_in_order: MAME: f836 getc0 prompt fe63; RTL: f836 prompt getc0 fe63
    two f836: marks_in_order: not one f836 mark in the RTL
    unfinished: both_runs_finished: a run did not finish
    program RAM: ram_at_checkpoint: 1 bytes differ
    video RAM: ram_at_checkpoint: 1 bytes differ
    cursor variable: ram_at_checkpoint: 1 bytes differ
    line buffer: ram_at_checkpoint: 1 bytes differ
    stack, scratch of the keys: 7 checks ok
    a glyph: grids_match: 1 cells differ, from 3,3
    attributes: rtl_cells_plain: 3 cells with attributes or highlight
    no count: rtl_cells_plain: no count
    cells not scanned: rtl_cells_scanned: 2340 cells not scanned
    grids_match: 2340 cells differ, from 0,0 0,1 0,2 0,3 0,4 0,5
    |}]

(* the last key is held to the checkpoint on one machine only *)
let%expect_test "compare_key_phase" =
  let case = parse "key . 120\ncheckpoint prompt\n" in
  let run label ~mame_up ~rtl_up =
    let up at = [ Printf.sprintf "key up . %d" at ] in
    let mame = side (stock_events @ up mame_up) and rtl = side (rtl_events @ up rtl_up) in
    Printf.printf "%s: " label;
    verdicts (Compare.run ~case ~mame ~rtl)
  in
  run "both held" ~mame_up:50 ~rtl_up:60;
  run "both let go" ~mame_up:35 ~rtl_up:38;
  run "one held" ~mame_up:50 ~rtl_up:38;
  [%expect
    {|
    both held: 7 checks ok
    both let go: 7 checks ok
    one held: last_key_phase: the last key is let go at another phase of the monitor
    |}]

let counted ?(late = 1150) () =
  [
    "mark f836 10";
    "mark getc0 20";
    "mark entry 30";
    "counter 0 100";
    "cell 30486 0 110";
    "cell 30487 0 120";
    "counter 1 1000";
    "row0 5 1100";
    "cell 30486 48 1010";
    "cell 30487 49 1020";
    "counter 2 2000";
    "cell 30486 48 2010";
    Printf.sprintf "cell 30487 50 %d" late;
    "row0 6 2100";
    "counter 3 3000";
    "done ok";
    "odd 0";
  ]

let%expect_test "compare_stamp" =
  let case = parse "key enter stamp 2 200\ncheckpoint 6000\n" in
  let machine ?(events = counted ()) ~sel ~prev () =
    side ~grid:(screen (digits sel)) ~previous:(screen (digits prev)) events
  in
  let run label ?(rtl = machine ~sel:2 ~prev:1 ()) ?(mame = machine ~sel:2 ~prev:1 ()) () =
    Printf.printf "%s: " label;
    verdicts (Compare.run ~case ~mame ~rtl)
  in
  run "same" ();
  run "RTL one field late" ~rtl:(machine ~sel:3 ~prev:2 ()) ();
  run "MAME one field early" ~mame:(machine ~sel:1 ~prev:0 ()) ();
  run "a field repeated" ~rtl:(machine ~sel:2 ~prev:2 ()) ();
  run "a stamp byte after the row 0 fill"
    ~rtl:(machine ~events:(counted ~late:2150 ()) ~sel:2 ~prev:1 ())
    ();
  [%expect
    {|
    same: 9 checks ok
    RTL one field late: grids_match: 1 cells differ, from 0,71
    stamps_match: stamps: MAME 2 (before 1), RTL 3 (before 2), expected 2
    MAME one field early: grids_match: 1 cells differ, from 0,71
    stamps_match: stamps: MAME 1 (before 0), RTL 2 (before 1), expected 2
    a field repeated: stamps_match: stamps: MAME 2 (before 1), RTL 2 (before 2), expected 2
    a stamp byte after the row 0 fill: stamp_write_before_prefetch_rtl: counter 2: the stamp is not written before the next fill
    |}]

let%expect_test "compare_late" =
  let case = parse "key enter\ncheckpoint 6000\ncutoff write 7b76\nstamp 4\n" in
  let cell = (15, 20, Char.code 'X') in
  let machine ?(row = 18) ?(sel = [ cell ]) ?(prev = []) () =
    let events =
      [
        "mark f836 10";
        "mark getc0 20";
        "mark entry 30";
        "counter 0 100";
        "cell 30486 0 110";
        "cell 30487 0 120";
        "counter 3 1000";
        "cell 30486 48 1010";
        "cell 30487 51 1020";
        "row0 5 1100";
        "late 31606 88 1500";
        Printf.sprintf "scanning %d 41" row;
        "done ok";
        "odd 0";
      ]
    in
    side ~grid:(screen (digits 4 @ sel)) ~previous:(screen (digits 3 @ prev)) events
  in
  let run label ?(rtl = machine ()) () =
    Printf.printf "%s: " label;
    verdicts (Compare.run ~case ~mame:(machine ()) ~rtl)
  in
  run "same" ();
  run "row 15 not yet fetched" ~rtl:(machine ~row:14 ()) ();
  run "the cell already in the field before" ~rtl:(machine ~prev:[ cell ] ()) ();
  run "the cell not shown" ~rtl:(machine ~sel:[] ()) ();
  [%expect
    {|
    same: 11 checks ok
    row 15 not yet fetched: late_write_after_row16_rtl: the raster is in row 14
    the cell already in the field before: late_cell_rtl: the cell is not in the selected field alone
    the cell not shown: grids_match: 1 cells differ, from 15,20
    late_cell_rtl: the cell is not in the selected field alone
    |}]

let%expect_test "case_presses" =
  let case = parse "key G\nkey enter stamp 4 200\ncheckpoint 6000\n" in
  let presses = Case.presses case ~after:1000 in
  List.iter
    (fun (p : Case.press) ->
      Printf.printf "%s down %d, %s\n" p.key p.down
        (match p.up with
        | At n -> Printf.sprintf "up %d" n
        | After_stamp { count; delay } -> Printf.sprintf "up %d clocks after count %d" delay count))
    presses;
  print_string (Case.script presses);
  [%expect
    {|
    G down 72112, up 196556
    enter down 267668, up 200 clocks after count 4
    key G down @72112
    key G up @196556
    key enter down @267668
    |}]
