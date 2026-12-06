(* The CRTC on the DMA controller ({!Crtc_rig}), programmed as the monitor does unless a test says
   otherwise. The screens are synthetic. *)
module Crtc = Rk86.Crtc
module R = Crtc_rig

let bit n v = v land (1 lsl n) <> 0

(* the status on the bus without a read, as the last clock showed it *)
let peek (t : R.t) =
  R.set t.i.a0 1;
  R.get t.o.crtc.rdata

let flag r = R.get r = 1

let%expect_test "geometry" =
  let t = R.displaying () in
  let start = t.cycles in
  let strobes = ref 0 and characters = ref 0 and retrace = ref 0 and column = ref 0 in
  let lines = ref 0 and blank_lines = ref 0 and rows = ref 0 in
  R.next_field t ~each:(fun t ->
      let s = t.o.crtc.scan in
      if flag s.strobe then incr strobes;
      if flag t.o.character then begin
        column := max !column (R.get s.column);
        rows := max !rows (R.get s.row);
        if R.get s.row = 0 && R.get s.line = 0 then begin
          incr characters;
          if flag t.o.crtc.hrtc then incr retrace
        end;
        if R.get s.column = 0 then begin
          incr lines;
          if flag t.o.crtc.vrtc then incr blank_lines
        end
      end);
  let dots = 6 * !characters in
  Printf.printf "%d+%d characters (last column %d), %d rows (last %d) of %d lines, %d in retrace\n"
    (!characters - !retrace) !retrace !column (!lines / 10) !rows 10 !blank_lines;
  Printf.printf "%dx%d dots, %d displayed positions, %d master clocks\n" dots !lines !strobes
    (t.cycles - start);
  [%expect
    {|
    78+8 characters (last column 85), 31 rows (last 30) of 10 lines, 10 in retrace
    516x310 dots, 23400 displayed positions, 319920 master clocks
    |}]

(* the monitor's burst space code 1 and count code 3 *)
let%expect_test "rom_bursts" =
  let t = R.displaying () in
  let fills = Hashtbl.create 31 in
  let drq = ref false and gap = ref 0 and bytes = ref 0 and bursts = ref [] and gaps = ref [] in
  let fill = ref (-1) in
  let finish () =
    if !bytes > 0 then bursts := !bytes :: !bursts;
    if !bursts <> [] then begin
      let shape = (List.rev !bursts, List.sort_uniq compare !gaps) in
      Hashtbl.replace fills shape (1 + Option.value ~default:0 (Hashtbl.find_opt fills shape))
    end;
    bursts := [];
    gaps := [];
    bytes := 0
  in
  R.next_field t ~each:(fun t ->
      let row = R.get t.o.crtc.fill.row and now = flag t.o.crtc.drq in
      if row <> !fill then begin
        finish ();
        fill := row
      end
      else if now && (not !drq) && !bytes > 0 then begin
        bursts := !bytes :: !bursts;
        gaps := !gap :: !gaps;
        bytes := 0
      end;
      if now then gap := 0 else if flag t.o.character then incr gap;
      if flag t.o.xfer then incr bytes;
      drq := now);
  finish ();
  Hashtbl.iter
    (fun (bursts, gaps) n ->
      let list l = String.concat " " (List.map string_of_int l) in
      Printf.printf "%d fills: bursts of %s bytes, %s character clocks apart\n" n (list bursts)
        (list gaps))
    fills;
  [%expect {| 30 fills: bursts of 8 8 8 8 8 8 8 8 8 6 bytes, 7 character clocks apart |}]

let%expect_test "ir_phase" =
  let t = R.displaying () in
  ignore (R.status t : int);
  let where (t : R.t) =
    let _, row, line, column = R.at t in
    Printf.sprintf "scan line %d (row %d line %d) column %d" (R.scan_line t) row line column
  in
  let ir t = bit Crtc.ir_bit (peek t) in
  R.until t ir;
  let first = t.cycles in
  Printf.printf "IR shows at %s\n" (where t);
  let field, _, _, _ = R.at t in
  let early = ref 0 and prefetch = ref None and bytes = ref 0 in
  R.next_field t ~each:(fun t ->
      if flag t.o.crtc.drq then
        if R.scan_line t < 300 then incr early
        else if !prefetch = None then
          prefetch :=
            Some
              (Printf.sprintf "%s, for field +%d row %d" (where t)
                 (R.get t.o.crtc.fill.field - field)
                 (R.get t.o.crtc.fill.row));
      if flag t.o.xfer && R.scan_line t >= 300 then incr bytes);
  Printf.printf "clocks with DRQ in scan lines 290-299: %d\n" !early;
  Printf.printf "DRQ then rises at %s\n" (Option.value ~default:"never" !prefetch);
  Printf.printf "bytes in the last retrace row: %d\n" !bytes;
  let accepted = R.status t in
  Printf.printf "status %02x, then %02x\n" accepted (R.get t.next.crtc.rdata);
  R.until t ir;
  Printf.printf "IR again after %d master clocks, at %s\n" (t.cycles - first) (where t);
  [%expect
    {|
    IR shows at scan line 290 (row 29 line 0) column 0
    clocks with DRQ in scan lines 290-299: 0
    DRQ then rises at scan line 300 (row 30 line 0) column 0, for field +1 row 0
    bytes in the last retrace row: 78
    status 64, then 44
    IR again after 319920 master clocks, at scan line 290 (row 29 line 0) column 0
    |}]

(* the read commits on the clock that sets IR; the byte it accepts is the one before that edge *)
let%expect_test "status_read_same_edge" =
  let t = R.displaying () in
  ignore (R.status t : int);
  R.until t (fun t ->
      let _, row, line, column = R.at t in
      (row, line, column) = (28, 9, 85));
  R.clocks t 10;
  let accepted = R.status t in
  Printf.printf "on a character clock: %b\n" (flag t.o.character);
  R.cycle t;
  let _, row, line, column = R.at t in
  Printf.printf "accepted %02x, then %02x, at row %d line %d column %d\n" accepted (peek t) row line
    column;
  [%expect
    {|
    on a character clock: true
    accepted 44, then 64, at row 29 line 0 column 0
    |}]

(* the screen changes in the memory during the vertical retrace: before the fill of row 0 it shows in
   the next field, after it only in the one after *)
let%expect_test "retrace_prefetch_row0" =
  let t = R.displaying () in
  let put text = Bytes.blit_string text 0 t.ram R.screen (String.length text) in
  let first_row cells = String.sub (R.text cells 0) 0 16 in
  R.until t (fun t -> R.scan_line t = 295);
  put "BEFORE THE FILL ";
  let field, _, _, _ = R.at t in
  let targets = Hashtbl.create 1 and first = ref max_int and last = ref 0 in
  R.next_field t ~each:(fun t ->
      if flag t.o.xfer then begin
        let f = t.o.crtc.fill in
        Hashtbl.replace targets (R.get f.field - field, R.get f.row) ();
        first := min !first (R.get t.o.addr);
        last := max !last (R.get t.o.addr)
      end;
      if R.scan_line t = 308 then put "AFTER THE FILL  ");
  Hashtbl.iter
    (fun (f, row) () ->
      Printf.printf "retrace bytes %04x-%04x for field +%d row %d\n" !first !last f row)
    targets;
  Printf.printf "the next field: %s\n" (first_row (R.field t));
  Printf.printf "the one after:  %s\n" (first_row (R.field t));
  [%expect
    {|
    retrace bytes 76d0-771d for field +1 row 0
    the next field: BEFORE THE FILL
    the one after:  AFTER THE FILL
    |}]

let print_rows cells rows = List.iter (fun r -> Printf.printf "%2d |%s|\n" r (R.text cells r)) rows

(* the bus is held from row 4 line 5 to row 6 line 5: the fill of row 6, which starts at row 5, gets
   nothing *)
let underrun (t : R.t) =
  let seen = ref [] and after = ref 0 and failed = ref false in
  let field, _, _, _ = R.at t in
  let cells =
    R.field t ~each:(fun t ->
        let line = R.scan_line t in
        t.held <- line >= 45 && line < 65;
        if flag t.o.crtc.underrun then begin
          failed := true;
          seen :=
            Printf.sprintf "underrun on the clock that ends scan line %d, for field +%d row %d" line
              (R.get t.o.crtc.fill.field - field)
              (R.get t.o.crtc.fill.row)
            :: !seen
        end
        else if !failed && line < 300 && flag t.o.crtc.drq then incr after)
  in
  List.iter print_endline (List.rev !seen);
  Printf.printf "clocks with DRQ from then to the last retrace row: %d\n" !after;
  cells

let%expect_test "underrun_blank" =
  let t = R.displaying () in
  let cells = underrun t in
  print_rows cells [ 0; 5; 6; 7; 29 ];
  Printf.printf "rows blank from row 6: %b\n"
    (List.for_all (fun r -> String.trim (R.text cells (6 + r)) = "") (List.init 24 Fun.id));
  let accepted = R.status t in
  Printf.printf "status %02x, then %02x\n" accepted (R.get t.next.crtc.rdata);
  (* the display is back after the retrace, with the controller where the underrun left it *)
  print_rows (R.field t) [ 0; 23; 24 ];
  [%expect
    {|
    underrun on the clock that ends scan line 59, for field +1 row 6
    clocks with DRQ from then to the last retrace row: 0
     0 |ROW 00: )*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./|
     5 |ROW 05: ./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./01234|
     6 |                                                                              |
     7 |                                                                              |
    29 |                                                                              |
    rows blank from row 6: true
    status 66, then 44
     0 |ROW 06: /0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./012345|
    23 |ROW 29: FGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJKL|
    24 |ROW 00: )*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./|
    |}]

let%expect_test "reinit_recovery" =
  let t = R.displaying () in
  ignore (underrun t);
  Printf.printf "the next field shows the screen: %b\n" (R.shows (R.field t) R.synthetic);
  R.entry_video t;
  R.next_field t;
  let first = R.shows (R.field t) R.synthetic in
  let second = R.shows (R.field t) R.synthetic in
  Printf.printf "after entry_video: %b, and in the next field: %b\n" first second;
  Printf.printf "status %02x\n" (R.status t);
  [%expect
    {|
    underrun on the clock that ends scan line 59, for field +1 row 6
    clocks with DRQ from then to the last retrace row: 0
    the next field shows the screen: false
    after entry_video: true, and in the next field: true
    status 64
    |}]

(* what the monitor's tape routines do: the DMA stopped and programmed again around Start Display and
   Preset Counters; the next command, here Load Cursor, releases the raster *)
let%expect_test "preset_counters" =
  let t = R.displaying () in
  R.until t (fun t -> R.scan_line t = 100);
  R.dma_write t 8 0x80;
  R.channel_two t;
  R.command t 0x27;
  R.command t 0xe0;
  R.dma_write t 8 0xa4;
  let moved = ref 0 and requests = ref 0 in
  R.clocks t 100_000 ~each:(fun t ->
      let _, row, line, column = R.at t in
      if (row, line, column) <> (30, 0, 0) || flag t.o.crtc.scan.strobe then incr moved;
      if flag t.o.crtc.drq then incr requests);
  Printf.printf "held at row 30 line 0 column 0: %d clocks elsewhere, %d with DRQ\n" !moved
    !requests;
  let released = t.cycles in
  R.command t 0x80;
  R.parameter t 8;
  R.parameter t 3;
  R.next_field t;
  Printf.printf "a field begins %d character clocks after the next command\n"
    ((t.cycles - released + 11) / 12);
  let cells = R.field t in
  Printf.printf "it shows the screen: %b\n" (R.shows cells R.synthetic);
  Array.iteri
    (fun r (lines : R.cell array array) ->
      Array.iteri
        (fun c (cell : R.cell) ->
          if cell.cursor then
            Printf.printf "cursor at row %d column %d, underline in line 9: %b\n" r c
              lines.(9).(c).lten)
        lines.(1))
    cells;
  [%expect
    {|
    held at row 30 line 0 column 0: 0 clocks elsewhere, 0 with DRQ
    a field begins 860 character clocks after the next command
    it shows the screen: true
    cursor at row 3 column 8, underline in line 9: true
    |}]

(* a row as the memory holds it: text, and attributes, each followed in the transparent mode by the
   byte that takes its position; spaces up to 78 positions, and codes that end the stream's row *)
type piece = Text of string | Attribute of int * char

let row pieces =
  let bytes = Buffer.create 100 and positions = ref 0 in
  List.iter
    (function
      | Text s ->
          Buffer.add_string bytes s;
          positions := !positions + String.length s
      | Attribute (a, c) ->
          Buffer.add_char bytes (Char.chr a);
          Buffer.add_char bytes c;
          incr positions)
    pieces;
  Buffer.add_string bytes (String.make (R.columns - !positions) ' ');
  Buffer.contents bytes

let blank = row []
let stream_at = 0x7000

(* the DMA's block is [stream], so every field takes it whole *)
let stream_screen ?parameters stream =
  let t = R.start () in
  Bytes.blit_string stream 0 t.ram stream_at (String.length stream);
  R.init_crtc ?parameters t;
  R.wait_ir t;
  let count = 0x4000 lor (String.length stream - 1) in
  List.iter
    (fun (a, v) -> R.dma_write t a v)
    [
      (8, 0x80);
      (4, stream_at land 0xff);
      (4, stream_at lsr 8);
      (5, count land 0xff);
      (5, count lsr 8);
      (8, 0xa4);
    ];
  R.next_field t;
  t

(* R reverse, U underline, H highlight *)
let attributes cells r =
  String.init R.columns (fun c ->
      let cell : R.cell = cells.(r).(1).(c) in
      if cell.rvv then 'R'
      else if cells.(r).(9).(c).lten && not cell.cursor then 'U'
      else if cell.hlgt then 'H'
      else '.')

let show cells r =
  print_rows cells [ r ];
  let a = attributes cells r in
  if String.exists (( <> ) '.') a then Printf.printf "   |%s|\n" a

let%expect_test "field_attributes" =
  let many = List.init 17 (fun k -> Attribute (0x80, Char.chr (Char.code 'A' + k))) in
  let stream =
    String.concat ""
      ([
         row [ Text "PLAIN "; Attribute (0x90, 'R'); Text "EVERSE"; Attribute (0x80, ' ') ];
         row [ Attribute (0xa0, 'U'); Text "NDER "; Attribute (0x81, 'H'); Text "IGH ON" ];
         row [ Text "TO THE NEXT ROW"; Attribute (0x80, ' ') ];
         row [ Text (String.make 77 '-'); Attribute (0x80, '>') ];
         row many;
         row [ Text "CHARACTER ATTRIBUTE \xc0 SHOWS BLANK" ];
       ]
      @ List.init 24 (fun _ -> blank))
  in
  let t = stream_screen stream in
  let flagged = ref 0 in
  ignore (R.status t : int);
  let cells = R.field t ~each:(fun t -> if flag t.o.crtc.unsupported then incr flagged) in
  List.iter (show cells) [ 0; 1; 2; 3; 4; 5; 6 ];
  Printf.printf "flagged clocks %d, status %02x\n" !flagged (R.status t);
  Printf.printf "the next field is the same: %b\n" (R.field t = cells);
  (* visible attributes: the position is blank, and the FIFO is not used *)
  let stream =
    String.concat "" (("AB\x90CD" ^ String.make 73 ' ') :: List.init 29 (fun _ -> blank))
  in
  let t = stream_screen ~parameters:[ 0x4d; 0x1d; 0x99; 0xd3 ] stream in
  show (R.field t) 0;
  [%expect
    {|
     0 |PLAIN REVERSE                                                                 |
       |......RRRRRRR.................................................................|
     1 |UNDER HIGH ON                                                                 |
       |UUUUUUHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHH|
     2 |TO THE NEXT ROW                                                               |
       |HHHHHHHHHHHHHHH...............................................................|
     3 |----------------------------------------------------------------------------->|
     4 |QBCDEFGHIJKLMNOPQ                                                             |
     5 |CHARACTER ATTRIBUTE   SHOWS BLANK                                             |
     6 |                                                                              |
    flagged clocks 1, status 65
    the next field is the same: true
     0 |AB CD                                                                         |
       |...RRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRR|
    |}]

(* F0 ends a row, F1 also stops the DMA for it after one more byte unless the code ends a burst; F2
   ends the screen, F3 also stops the DMA up to the vertical retrace. The rows behind a stop follow in
   the memory at once. *)
let%expect_test "special_codes" =
  let screen last =
    String.concat ""
      [
        row [ Text "END OF ROW \xf0 HIDDEN" ]; "STOP\xf1*"; "STOP AT\xf1"; row [ Text "NEXT" ]; last;
      ]
  in
  let show_screen what t =
    print_endline what;
    let transfers = ref 0 in
    let cells = R.field t ~each:(fun t -> if flag t.o.xfer then incr transfers) in
    Printf.printf "%d bytes a field\n" !transfers;
    print_rows cells [ 0; 1; 2; 3; 4; 5; 29 ];
    Printf.printf "the next field is the same: %b\n" (R.field t = cells)
  in
  show_screen "F3" (stream_screen (screen "LAST\xf3*"));
  show_screen "F2"
    (stream_screen
       (screen
          (String.concat ""
             (row [ Text "LAST\xf2 HIDDEN" ] :: List.init 25 (fun _ -> row [ Text "NOT SHOWN" ])))));
  [%expect
    {|
    F3
    176 bytes a field
     0 |END OF ROW                                                                    |
     1 |STOP                                                                          |
     2 |STOP AT                                                                       |
     3 |NEXT                                                                          |
     4 |LAST                                                                          |
     5 |                                                                              |
    29 |                                                                              |
    the next field is the same: true
    F2
    2198 bytes a field
     0 |END OF ROW                                                                    |
     1 |STOP                                                                          |
     2 |STOP AT                                                                       |
     3 |NEXT                                                                          |
     4 |LAST                                                                          |
     5 |                                                                              |
    29 |                                                                              |
    the next field is the same: true
    |}]

let%expect_test "crtc_commands" =
  let t = R.start () in
  let status what = Printf.printf "%-34s status %02x\n" what (R.status t) in
  R.init_crtc t;
  status "Reset, parameters, Start Display";
  R.command t 0x40;
  status "Stop Display";
  R.command t 0xc0;
  status "Disable Interrupt";
  R.command t 0xa0;
  status "Enable Interrupt";
  R.command t 0x80;
  R.parameter t 8;
  R.parameter t 3;
  status "Load Cursor";
  R.parameter t 0;
  status "a parameter too many";
  R.command t 0x60;
  let a = R.crtc_read t 0 in
  let b = R.crtc_read t 0 in
  Printf.printf "light pen %02x %02x\n" a b;
  status "Read Light Pen";
  ignore (R.crtc_read t 0 : int);
  status "a read too many";
  R.command t 0x80;
  R.command t 0xa0;
  status "a command for a parameter";
  R.command t 0x00;
  status "Reset";
  let flagged byte =
    R.command t 0x00;
    Printf.printf "first parameter %02x flagged %b\n" byte (R.crtc_write t 0 byte)
  in
  List.iter flagged [ 0x4f; 0x50; 0xcd ];
  [%expect
    {|
    Reset, parameters, Start Display   status 44
    Stop Display                       status 40
    Disable Interrupt                  status 00
    Enable Interrupt                   status 40
    Load Cursor                        status 40
    a parameter too many               status 48
    light pen 00 00
    Read Light Pen                     status 40
    a read too many                    status 48
    a command for a parameter          status 48
    Reset                              status 00
    first parameter 4f flagged false
    first parameter 50 flagged true
    first parameter cd flagged true
    |}]

let%expect_test "synthetic_screen" =
  let t = R.displaying () in
  let cells = R.field t in
  print_rows cells (List.init R.rows Fun.id);
  let blanked line =
    Array.for_all (fun r -> Array.for_all (fun (c : R.cell) -> c.vsp) r.(line)) cells
  in
  let like line =
    Array.for_all
      (fun r ->
        Array.for_all2
          (fun (a : R.cell) (b : R.cell) -> (a.char, a.vsp) = (b.char, b.vsp))
          r.(line) r.(1))
      cells
  in
  Printf.printf "lines 1-8 show the same, lines 0 and 9 are blank: %b\n"
    (List.for_all like [ 2; 3; 4; 5; 6; 7; 8 ] && blanked 0 && blanked 9);
  [%expect
    {|
     0 |ROW 00: )*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./|
     1 |ROW 01: *+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0|
     2 |ROW 02: +,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./01|
     3 |ROW 03: ,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./012|
     4 |ROW 04: -./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123|
     5 |ROW 05: ./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./01234|
     6 |ROW 06: /0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./012345|
     7 |ROW 07: 0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456|
     8 |ROW 08: 123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./01234567|
     9 |ROW 09: 23456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./012345678|
    10 |ROW 10: 3456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789|
    11 |ROW 11: 456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:|
    12 |ROW 12: 56789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:;|
    13 |ROW 13: 6789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:;<|
    14 |ROW 14: 789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:;<=|
    15 |ROW 15: 89:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:;<=>|
    16 |ROW 16: 9:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:;<=>?|
    17 |ROW 17: :;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:;<=>?@|
    18 |ROW 18: ;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:;<=>?@A|
    19 |ROW 19: <=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:;<=>?@AB|
    20 |ROW 20: =>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:;<=>?@ABC|
    21 |ROW 21: >?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:;<=>?@ABCD|
    22 |ROW 22: ?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:;<=>?@ABCDE|
    23 |ROW 23: @ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:;<=>?@ABCDEF|
    24 |ROW 24: ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:;<=>?@ABCDEFG|
    25 |ROW 25: BCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGH|
    26 |ROW 26: CDEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHI|
    27 |ROW 27: DEFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJ|
    28 |ROW 28: EFGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJK|
    29 |ROW 29: FGHIJKLMNOPQRSTUVWXYZ[\]^_!"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJKL|
    lines 1-8 show the same, lines 0 and 9 are blank: true
    |}]

(* the lit dots of the field that follows, a line of a cell as one number; the dots of a position
   come out during the character clock after the one that leaves it *)
let dots (t : R.t) =
  let cells = Array.init R.rows (fun _ -> Array.init R.columns (fun _ -> Array.make 10 (-1))) in
  let at = ref None and taken = ref 0 and bits = ref 0 and highlit = ref 0 and stray = ref 0 in
  let field, _, _, _ = R.at t in
  let each (t : R.t) =
    let v = t.o.video in
    if flag v.dot_ce then
      if flag v.active then begin
        bits := (!bits lsl 1) lor R.get v.dot;
        incr taken;
        if flag v.hlgt then incr highlit;
        match !at with
        | Some (row, line, column) when !taken = Rk86.Glyph.width ->
            cells.(row).(column).(line) <- !bits
        | _ -> ()
      end
      else if flag v.dot then incr stray;
    let s = t.o.crtc.scan in
    if flag s.strobe then begin
      at := Some (R.get s.row, R.get s.line, R.get s.column);
      taken := 0;
      bits := 0
    end
  in
  R.next_field t ~each;
  (* the dots of the last position *)
  R.clocks t 12 ~each;
  (field, cells, !highlit, !stray)

(* whether every cell shows [render] of its code, the number of cells, and of codes among them *)
let compare_cells cells ~code ~render =
  let codes = Hashtbl.create 128 and equal = ref 0 in
  Array.iteri
    (fun row ->
      Array.iteri (fun column lines ->
          Hashtbl.replace codes (code row column) ();
          if lines = render row column (code row column) then incr equal))
    cells;
  Printf.printf "%d of %d cells as Glyph.render, %d codes\n" !equal (R.rows * R.columns)
    (Hashtbl.length codes)

(* every code, with the monitor's parameters; the dots are font bytes, so only verdicts are
   printed *)
let%expect_test "dots_match_glyph" =
  let code row column = ((row * R.columns) + column) land 0x7f in
  let params = (0x4d, 0x1d, 0x99, 0x93) in
  let t = R.start () in
  R.load t (fun row column -> Char.chr (code row column));
  R.entry_video t;
  R.command t 0x80;
  R.parameter t 8;
  R.parameter t 3;
  R.next_field t;
  let field, cells, highlit, stray = dots t in
  Printf.printf "cursor on in this field: %b\n" (not (bit 3 field));
  compare_cells cells ~code ~render:(fun row column code ->
      Rk86.Glyph.render ~cursor:(row = 3 && column = 8) ~params code);
  Printf.printf "highlighted dots %d, lit dots outside the positions %d\n" highlit stray;
  (* again under an attribute that reverses, underlines and highlights the whole screen: the first
     position shows the byte behind the attribute *)
  let stream =
    String.init
      ((R.rows * R.columns) + 1)
      (fun k -> if k = 0 then '\xb1' else Char.chr ((k - 1) land 0x7f))
  in
  let t = stream_screen stream in
  let _, cells, highlit, stray = dots t in
  compare_cells cells ~code ~render:(fun _ _ code ->
      Rk86.Glyph.render ~rvv:true ~lten:true ~params code);
  Printf.printf "highlighted dots %d, lit dots outside the positions %d\n" highlit stray;
  [%expect
    {|
    cursor on in this field: true
    2340 of 2340 cells as Glyph.render, 128 codes
    highlighted dots 0, lit dots outside the positions 0
    2340 of 2340 cells as Glyph.render, 128 codes
    highlighted dots 140400, lit dots outside the positions 0
    |}]
