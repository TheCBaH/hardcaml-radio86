(* The raster, DMA feed and video RAM models on a program of our own over a synthetic screen, which
   the CRTC shows with the monitor's parameters. *)
open Rig
module Raster = Rk86_observe.Raster
module Dma_feed = Rk86_observe.Dma_feed
module Vram = Rk86_observe.Vram
module Bus_owner = Rk86_observe.Bus_owner
module Render = Rk86_observe.Render
module Events = Rk86_observe.Events

(* The program, from the ROM at f800 through the reset shadow:
     f803  reset the CRTC, give it 4d 1d 99 93, start the display, read the status
     f823  wait for the frame flag, then start DMA channel 2 at 76d0 for 2341 bytes, autoload
     f849  at each of two flags write the stamp, 1 then 2, to the first cell of the screen
     f85e  wait past the fetch of row 15 of the field that follows, then write X to its column 5
     f86c  at the next flag write the stamp 3, and stop *)
let program =
  let sta data addr =
    Printf.sprintf "\x3e%c\x32%c%c" (Char.chr data)
      (Char.chr (addr land 0xff))
      (Char.chr (addr lsr 8))
  in
  let flag at = Printf.sprintf "\x3a\x01\xc0\xe6\x20\xca%c\xf8" (Char.chr at) in
  let code =
    String.concat ""
      ([ "\xc3\x03\xf8"; "\xaf\x32\x01\xc0" ]
      @ List.map (fun p -> sta p 0xc000) [ 0x4d; 0x1d; 0x99; 0x93 ]
      @ [ sta 0x27 0xc001; "\x3a\x01\xc0"; flag 0x23 ]
      @ [ sta 0x80 0xe008; sta 0xd0 0xe004; sta 0x76 0xe004; sta 0x24 0xe005; sta 0x49 0xe005 ]
      @ [ sta 0xa4 0xe008; "\x0e\x31"; flag 0x4b; "\x79\x32\xd0\x76\x0c\x79\xfe\x33\xc2\x4b\xf8" ]
      @ [ "\x21\xc6\x02\x2b\x7c\xb5\xc2\x61\xf8"; sta (Char.code 'X') 0x7b67 ]
      @ [ flag 0x6c; sta (Char.code '3') 0x76d0; "\xc3\x79\xf8" ])
  in
  assert (String.length code = 0x7c);
  code ^ String.make (2048 - String.length code) '\000'

(* letters that move along by the row, 0 in the stamp's cell, an end of row code in row 20, a reverse
   attribute with its byte in row 22, which takes one byte more of the memory, and an end of screen
   code in row 27 *)
let image =
  let ram = Bytes.make Rk86.Ram.words '\000' in
  for k = 0 to (30 * 78) + 1 do
    let row = k / 78 and column = k mod 78 in
    Bytes.set ram (Vram.base + k) (Char.chr (0x20 + ((row + column) mod 64)))
  done;
  let put row column byte = Bytes.set ram (Vram.base + (row * 78) + column) (Char.chr byte) in
  put 0 0 (Char.code '0');
  put 20 40 0xf0;
  put 22 10 0x90;
  put 27 11 0xf2;
  Bytes.to_string ram

type field = {
  frame : Raster.frame;
  report : Dma_feed.report option;
  differs : (int * int list) list;  (** From the video RAM as the field's end left it. *)
}

type run = {
  fields : field list;
  rows : Dma_feed.row list;
  writes : Vram.write list;
  bus : Bus_owner.out list;
  early : Vram.t;  (** As the first scan of field 1 found it. *)
  unloaded : Vram.t;  (** Without the image, at the end. *)
  last : Vram.t;  (** After the RESET that ends the run. *)
  reset_epoch : int;
  records : int;
  unrendered : int;
}

type state = { models : Analysis.t; run : run }

let record s (r : Analysis.record) =
  let run = s.run in
  let run =
    {
      run with
      records = run.records + 1;
      unrendered = run.unrendered + Bool.to_int (not (renders r));
    }
  in
  let run =
    match r with
    | Field frame ->
        let visible = Dma_feed.visible (Analysis.dma_feed s.models) in
        let differs = Vram.differences (Analysis.vram s.models) ~visible frame in
        { run with fields = run.fields @ [ { frame; report = None; differs } ] }
    | Field_check report ->
        let add f = if f.frame.field = report.field then { f with report = Some report } else f in
        { run with fields = List.map add run.fields }
    | Dma_row row -> { run with rows = run.rows @ [ row ] }
    | Vram_write w -> { run with writes = run.writes @ [ w ] }
    | Bus_owner o -> { run with bus = run.bus @ [ o ] }
    | Monitor _ | Keyboard _ -> run
  in
  { s with run }

let step s (e : Events.t) =
  let early =
    match e with
    | Crtc (Scan { field = Some 1; row = Some 0; line = Some 0; column = Some 0; _ }) ->
        Analysis.vram s.models
    | _ -> s.run.early
  in
  let reset_epoch =
    match e with Bus (Rk86_observe.Commits.Reset r) -> r.epoch | _ -> s.run.reset_epoch
  in
  let unloaded = fst (Vram.step s.run.unloaded e) in
  let models, records = Analysis.step s.models e in
  List.fold_left record { models; run = { s.run with early; unloaded; reset_epoch } } records

(* four fields after the one that programs the CRTC, then a RESET *)
let drive (t : Sim.t) =
  Rk86.Scenario.until t (fun t -> Sim.get t.o.obs_frame = 1 && Sim.get t.o.scan.field = 4);
  Rk86.Scenario.ticks t 4;
  Sim.set t.i.rst_in 1;
  Rk86.Scenario.clocks t 3;
  Sim.set t.i.rst_in 0;
  Rk86.Scenario.ticks t 20

(* the clocks HLDA is high, by the fill target, counted from the bench's pins *)
let held : (int * int, int) Hashtbl.t = Hashtbl.create 64

let count (t : Sim.t) =
  if Sim.get t.o.pins.hlda = 1 then
    let target = (Sim.get t.o.fill.field, Sim.get t.o.fill.row) in
    Hashtbl.replace held target (1 + Option.value (Hashtbl.find_opt held target) ~default:0)

let run =
  lazy
    (let empty = Vram.init () in
     let init =
       {
         models = Analysis.init ~ram:image ();
         run =
           {
             fields = [];
             rows = [];
             writes = [];
             bus = [];
             early = empty;
             unloaded = empty;
             last = empty;
             reset_epoch = 0;
             records = 0;
             unrendered = 0;
           };
       }
     in
     let s, _ = observe ~each:count ~rom:program ~ram:image ~init ~f:step drive in
     let models, records = Analysis.finish s.models in
     let s = List.fold_left record { s with models } records in
     { s.run with last = Analysis.vram s.models })

let field n = List.find (fun f -> f.frame.field = Some n) (Lazy.force run).fields

let dma n row =
  List.find (fun (r : Dma_feed.row) -> r.field = Some n && r.row = Some row) (Lazy.force run).rows

let shown n row column = Raster.glyph (Raster.codes (field n).frame ~row).(column)
let cell = function Some b -> Raster.glyph (Some b) | None -> "~"

(* the master cycle of the first or last scan of a row of a field *)
let scanned ~last n row =
  let f = (field n).frame in
  let line = if last then f.lines - 1 else 0 and column = if last then f.columns - 1 else 0 in
  (Option.get (Raster.scan f ~row ~line ~column)).cycle

let%expect_test "raster_matches_vram_settled" =
  let r = Lazy.force run in
  List.iter
    (fun f ->
      List.iter print_endline (Rk86_observe.Render.to_text (Field_check (Option.get f.report)));
      Printf.printf "  rows unlike the video RAM at its end: %s\n"
        (match f.differs with
        | [] -> "none"
        | l when List.length l > 3 -> string_of_int (List.length l)
        | l ->
            String.concat ", "
              (List.map
                 (fun (row, c) ->
                   Printf.sprintf "%d at column %s" row
                     (String.concat " " (List.map string_of_int c)))
                 l)))
    r.fields;
  let text = Raster.text (field 4).frame in
  List.iter (fun k -> print_endline (List.nth text k)) [ 0; 1; 16; 21; 23; 28; 29; 30 ];
  List.iter print_endline (List.filteri (fun k _ -> k >= 31 && k < 34) text);
  (* a frame that does not show what was fed is reported *)
  let f = field 4 in
  let planted = { f.frame with scans = Array.copy f.frame.scans } in
  let k = (3 * planted.lines * planted.columns) + 7 in
  planted.scans.(k) <- Option.map (fun s -> { s with Events.char = Some 0x7f }) planted.scans.(k);
  let feed =
    List.fold_left
      (fun feed (r : Dma_feed.row) ->
        if r.field <> Some 4 then feed
        else
          let target = { Events.cycle = r.first; buf = Some 0; field = r.field; row = r.row } in
          let feed, _ = Dma_feed.step feed (Crtc (Fill target)) in
          List.fold_left
            (fun feed data ->
              let commit =
                {
                  Rk86_observe.Commits.cycle = r.first;
                  epoch = 0;
                  write = Some false;
                  addr = None;
                  data;
                  owner = Some Dma;
                }
              in
              let dack =
                {
                  Events.cycle = r.first;
                  drq = None;
                  hrq = None;
                  hlda = None;
                  dack = Some 4;
                  tc = None;
                }
              in
              let feed, _ = Dma_feed.step feed (Dma dack) in
              fst (Dma_feed.step feed (Bus (Commit commit))))
            feed r.bytes)
      Dma_feed.init r.rows
  in
  let report = snd (Dma_feed.compare feed planted) in
  Printf.printf "planted: %d as fed, mismatched %s\n" report.matched
    (String.concat ", "
       (List.map
          (fun (row, c) ->
            Printf.sprintf "row %d columns %s" row (String.concat " " (List.map string_of_int c)))
          report.mismatched));
  Printf.printf "records without a JSON line: %d of %d\n" r.unrendered r.records;
  [%expect
    {|
    @320895 field 0 check: 30 rows, 0 as fed, 30 explained, 0 mismatched
      explained: row 0 display off, row 1 display off, row 2 underrun, row 3 underrun, row 4 underrun, row 5 underrun, row 6 underrun, row 7 underrun, row 8 underrun, row 9 underrun, row 10 underrun, row 11 underrun, row 12 underrun, row 13 underrun, row 14 underrun, row 15 underrun, row 16 underrun, row 17 underrun, row 18 underrun, row 19 underrun, row 20 underrun, row 21 underrun, row 22 underrun, row 23 underrun, row 24 underrun, row 25 underrun, row 26 underrun, row 27 underrun, row 28 underrun, row 29 underrun
      rows unlike the video RAM at its end: 28
    @640815 field 1 check: 30 rows, 28 as fed, 2 explained, 0 mismatched
      codes: row 20 40=f0, row 22 10=90, row 27 10=f2
      explained: row 28 screen ended, row 29 screen ended
      rows unlike the video RAM at its end: 0 at column 0
    @960735 field 2 check: 30 rows, 28 as fed, 2 explained, 0 mismatched
      codes: row 20 40=f0, row 22 10=90, row 27 10=f2
      explained: row 28 screen ended, row 29 screen ended
      rows unlike the video RAM at its end: 0 at column 0
    @1280655 field 3 check: 30 rows, 28 as fed, 2 explained, 0 mismatched
      codes: row 20 40=f0, row 22 10=90, row 27 10=f2
      explained: row 28 screen ended, row 29 screen ended
      rows unlike the video RAM at its end: 0 at column 0, 15 at column 5
    @1600575 field 4 check: 30 rows, 28 as fed, 2 explained, 0 mismatched
      codes: row 20 40=f0, row 22 10=90, row 27 10=f2
      explained: row 28 screen ended, row 29 screen ended
      rows unlike the video RAM at its end: none
    field 4 @1280667-1600575 78x30, 10 lines, cursor 0,0
    |3!"#¤%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_ !"#¤%&'()*+,-|
    |/0123X56789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_ !"#¤%&'()*+,-./0123456789:;<|
    |456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[                                      |
    |6789:;<=>?ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_ !"#¤%&'()*+,-./0123456789:;<=>?@ABC7|
    |<=>?@ABCDE                                                                    |
    |                                                                              |
    |                                                                              |
      cell 22,10: attr=10 reverse
      cell 22,11: attr=10 reverse
      cell 22,12: attr=10 reverse
    planted: 27 as fed, mismatched row 3 columns 7
    records without a JSON line: 0 of 567
    |}]

let%expect_test "write_after_prefetch_next_frame" =
  let r = Lazy.force run in
  let w = List.find (fun (w : Vram.write) -> w.row = 15) r.writes in
  let fed = dma 3 15 in
  Printf.printf
    "write of %s to %d,%d, in field 3: after row 15 was fed %b, after row 16 began %b, before its \
     end %b\n"
    (cell w.data) w.row w.column (w.cycle > fed.last)
    (w.cycle > scanned ~last:false 3 16)
    (w.cycle < (field 3).frame.cycle);
  List.iter
    (fun n ->
      Printf.printf "field %d: fed %s, shows %s\n" n
        (cell (List.nth (dma n 15).bytes 5))
        (shown n 15 5))
    [ 3; 4 ];
  [%expect
    {|
    write of X to 15,5, in field 3: after row 15 was fed true, after row 16 began true, before its end true
    field 3: fed 4, shows 4
    field 4: fed X, shows X
    |}]

let%expect_test "prefetch_row0_identity" =
  List.iter
    (fun n ->
      let fed = dma n 0 in
      Printf.printf
        "row 0 of field %d: %d bytes, after the last row of field %d was scanned %b, before it \
         ended %b\n"
        n (List.length fed.bytes) (n - 1)
        (fed.first > scanned ~last:true (n - 1) 29)
        (fed.last < (field (n - 1)).frame.cycle);
      Printf.printf "  fed %s; field %d shows %s, field %d shows %s\n"
        (cell (List.hd fed.bytes))
        (n - 1)
        (shown (n - 1) 0 0)
        n (shown n 0 0))
    [ 2; 3; 4 ];
  [%expect
    {|
    row 0 of field 2: 78 bytes, after the last row of field 1 was scanned true, before it ended true
      fed 1; field 1 shows 0, field 2 shows 1
    row 0 of field 3: 78 bytes, after the last row of field 2 was scanned true, before it ended true
      fed 2; field 2 shows 1, field 3 shows 2
    row 0 of field 4: 78 bytes, after the last row of field 3 was scanned true, before it ended true
      fed 3; field 3 shows 2, field 4 shows 3
    |}]

let%expect_test "nonzero_preload_before_first_write" =
  let r = Lazy.force run in
  let as_loaded v =
    List.for_all
      (fun k ->
        let row = k / 78 and column = k mod 78 in
        Vram.byte v ~row ~column = Some (Char.code image.[Vram.base + k])
        && Vram.written v ~row ~column = None)
      (List.init (30 * 78) Fun.id)
  in
  let first = List.hd r.writes in
  Printf.printf "at the first scan of field 1: the image %b, before the first write %b\n"
    (as_loaded r.early)
    (scanned ~last:false 1 0 < first.cycle);
  Printf.printf "field 1 shows %s at 0,0, %d writes in all\n" (shown 1 0 0) (List.length r.writes);
  List.iter
    (fun (w : Vram.write) -> Printf.printf "write %d,%d = %s\n" w.row w.column (cell w.data))
    r.writes;
  Printf.printf "after the RESET of epoch %d:\n" r.reset_epoch;
  List.iter
    (fun (row, column) ->
      Printf.printf "  %d,%d = %s, %s; without the image %s\n" row column
        (cell (Vram.byte r.last ~row ~column))
        (if Vram.written r.last ~row ~column = None then "as loaded" else "written")
        (cell (Vram.byte r.unloaded ~row ~column)))
    [ (0, 0); (15, 5); (1, 1) ];
  [%expect
    {|
    at the first scan of field 1: the image true, before the first write true
    field 1 shows 0 at 0,0, 4 writes in all
    write 0,0 = 1
    write 0,0 = 2
    write 15,5 = X
    write 0,0 = 3
    after the RESET of epoch 1:
      0,0 = 3, written; without the image 3
      15,5 = X, written; without the image X
      1,1 = ", as loaded; without the image ~
    |}]

let%expect_test "dma_owned_cycles_per_row" =
  let r = Lazy.force run in
  let rows = List.filter_map (function Bus_owner.Row r -> Some r | _ -> None) r.bus in
  let fields = List.filter_map (function Bus_owner.Field f -> Some f | _ -> None) r.bus in
  let truth (b : Bus_owner.row) =
    Option.value ~default:0 (Hashtbl.find_opt held (Option.get b.field, Option.get b.row))
  in
  let count p l = List.length (List.filter p l) in
  Printf.printf "%d rows in %d fields; rows whose clocks differ from the pins: %d\n"
    (List.length rows) (List.length fields)
    (count (fun (b : Bus_owner.row) -> b.owned <> truth b) rows);
  let fed (b : Bus_owner.row) =
    List.find_opt (fun (d : Dma_feed.row) -> d.field = b.field && d.row = b.row) r.rows
  in
  Printf.printf "rows whose bytes differ from the DMA feed's: %d\n"
    (count
       (fun (b : Bus_owner.row) ->
         b.bytes <> match fed b with Some d -> List.length d.bytes | None -> 0)
       rows);
  let sum_of (f : Bus_owner.field) =
    List.filter (fun (b : Bus_owner.row) -> b.field = f.field) rows
    |> List.fold_left
         (fun (o, y, n) (b : Bus_owner.row) -> (o + b.owned, y + b.bytes, n + 1))
         (0, 0, 0)
  in
  Printf.printf "fields whose totals are those of their rows: %d of %d\n"
    (count (fun f -> sum_of f = (f.owned, f.bytes, f.rows)) fields)
    (List.length fields);
  let held_for n =
    List.sort_uniq compare
      (List.filter_map
         (fun (b : Bus_owner.row) -> if b.bytes = n then Some (b.owned, b.bursts) else None)
         rows)
  in
  List.iter
    (fun n ->
      Printf.printf "rows of %d bytes hold the CPU for %s\n" n
        (String.concat " or "
           (List.map (fun (o, b) -> Printf.sprintf "%d clocks in %d bursts" o b) (held_for n))))
    [ 0; 78; 79 ];
  let f = List.find (fun (f : Bus_owner.field) -> f.field = Some 2) fields in
  Printf.printf "field 2: %d rows, %d bytes, held %d of %d clocks, the CPU committed %d times\n"
    f.rows f.bytes f.owned (Rk86_clock.diff f.last f.first) f.cpu;
  Printf.printf "CPU commits while HLDA is high or DMA commits while it is low: %d\n"
    (count (function Bus_owner.Violation _ -> true | _ -> false) r.bus);
  [%expect
    {|
    123 rows in 6 fields; rows whose clocks differ from the pins: 0
    rows whose bytes differ from the DMA feed's: 0
    fields whose totals are those of their rows: 6 of 6
    rows of 0 bytes hold the CPU for 0 clocks in 0 bursts or 19 clocks in 1 bursts
    rows of 78 bytes hold the CPU for 2988 clocks in 10 bursts
    rows of 79 bytes hold the CPU for 3024 clocks in 10 bursts
    field 2: 30 rows, 2341 bytes, held 89676 of 319920 clocks, the CPU committed 7739 times
    CPU commits while HLDA is high or DMA commits while it is low: 0
    |}]
