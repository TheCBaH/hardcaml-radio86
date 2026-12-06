(* The Intel 8275 CRT controller after its data sheet, on the character clock enable [tick].

   Raster: a line is the programmed characters and the horizontal retrace, a field the displayed rows
   and the vertical retrace rows, each of the programmed lines. The raster stands at the top left
   corner from RESET until a Reset command has all its parameters, then runs on: a later Reset command
   does not stop the counters, which wrap where they reach or pass the programmed ends. [field]
   counts the fields from there; a field begins with its first displayed row, so the vertical retrace
   belongs to its end.

   Row buffers: the fill of a displayed row starts at the start of the row before it, that of row 0
   at the start of the last retrace row, so for the next field. It goes to the buffer that is not on
   screen, and the two change roles where the row begins. A fill unfinished by then is an underrun:
   DU is set, the screen stays blank and no DMA is requested until the next vertical retrace. Rows no
   fill was started for are blank. DRQ rises as a fill starts, falls with the DACK of the last byte
   of a burst or of the row, and rises again after that byte and the programmed burst space, counted
   from the fall. Bytes are counted by [xfer].

   Codes: the special codes F0-F3 blank the rest of the row or of the screen, F1 and F3 also stop the
   DMA after the next byte if they end neither a burst nor the row. A field attribute (80-BF) takes a
   position of the row; in the transparent mode the byte after it goes to the row's FIFO and is shown
   there, otherwise the position is blank. Attributes hold up to the next one or the end of the field.

   Preset Counters sets the raster to the start of the last retrace row, so that the next fill is
   that of row 0, and holds it until another command (MAME's reading; the data sheet names the top
   left corner and says nothing of the fill).

   The cursor blinks with a period of 16 fields, blinking characters with one of 32.

   Not modelled, and flagged: spaced rows, more than 80 characters, the character attributes (C0-EF,
   F4-FF), which show blank. The light pen has no input: its registers read 0. *)
open Hardcaml
open Signal

module I = struct
  type 'a t = {
    clock : 'a;
    rst_in : 'a;
    tick : 'a;  (** the character clock *)
    read : 'a;  (** a strobe: a read commits *)
    write : 'a;
    a0 : 'a;  (** 0: the parameter register; 1: command and status *)
    wdata : 'a; [@bits 8]
    dack : 'a;  (** the DMA channel of the CRTC is acknowledged *)
    xfer : 'a;  (** one master clock: a byte of that channel is accepted *)
    data : 'a; [@bits 8]
  }
  [@@deriving hardcaml]
end

(** The raster and what it shows of the character at its position, up to the character clock that ends
    it. Out of the displayed area, and while the screen is blank, [vsp] is high and the rest of the
    video is low. *)
module Scan = struct
  type 'a t = {
    strobe : 'a;  (** one master clock: the character clock that ends a displayed position *)
    field : 'a; [@bits 16]
    row : 'a; [@bits 7]
    line : 'a; [@bits 4]  (** of the row *)
    column : 'a; [@bits 8]
    char : 'a; [@bits 7]
    attr : 'a; [@bits 6]  (** the field attribute in effect: U R GG B H from bit 5 *)
    vsp : 'a;
    lten : 'a;
    rvv : 'a;
    hlgt : 'a;
    cursor : 'a;  (** the cursor shows here *)
  }
  [@@deriving hardcaml]
end

(** The row buffer being filled, and the row it is filled for. *)
module Fill = struct
  type 'a t = { buf : 'a; field : 'a; [@bits 16] row : 'a [@bits 7] } [@@deriving hardcaml]
end

module O = struct
  type 'a t = {
    rdata : 'a; [@bits 8]
    drq : 'a;
    scan : 'a Scan.t; [@rtlprefix "scan_"]
    fill : 'a Fill.t; [@rtlprefix "fill_"]
    lc : 'a; [@bits 4]  (** the line counter outputs, in the programmed mode *)
    hrtc : 'a;
    vrtc : 'a;
    frame : 'a;  (** one master clock: a field ends *)
    underrun : 'a;  (** one master clock: the row of [fill] begins without its data *)
    unsupported : 'a;
  }
  [@@deriving hardcaml]
end

(* the command codes, in the top three bits *)
let reset_command = 0
let start_display = 1
let stop_display = 2
let read_light_pen = 3
let load_cursor = 4
let enable_interrupt = 5
let disable_interrupt = 6
let preset_counters = 7

(* status bits *)
let ie_bit = 6
let ir_bit = 5
let ic_bit = 3
let ve_bit = 2
let du_bit = 1
let fo_bit = 0

(* the parameters expected *)
let no_parameters = 0
let screen_parameters = 1
let cursor_parameters = 2
let row_buffer = 128 (* the part of the address of each, 80 used *)
let fifo = 16

(** With [frame_interrupt] false IR is never set. *)
let create ?(frame_interrupt = true) (i : t I.t) =
  let spec = Reg_spec.create ~clock:i.clock ~clear:i.rst_in () in
  let reg_ w = Always.Variable.reg ~width:w spec in
  let p1 = reg_ 8 and p2 = reg_ 8 and p3 = reg_ 8 and p4 = reg_ 8 in
  let burst_code = reg_ 5 and cursor_column = reg_ 8 and cursor_row = reg_ 7 in
  let expected = reg_ 3 and target = reg_ 2 and light_pen = reg_ 2 and programmed = reg_ 1 in
  let ie = reg_ 1 and ve = reg_ 1 and ir = reg_ 1 and du = reg_ 1 and ic = reg_ 1 and fo = reg_ 1 in
  let column = reg_ 8 and line = reg_ 4 and row = reg_ 7 and field = reg_ 16 in
  let preset = reg_ 1 and resume = reg_ 1 in
  (* the DMA of the display is on; stopped up to the next vertical retrace *)
  let enabled = reg_ 1 and stopped = reg_ 1 in
  (* a fill was started and its row has not begun; it has all its bytes *)
  let pending = reg_ 1 and filled = reg_ 1 in
  let fill_buf = reg_ 1 and fill_field = reg_ 16 and fill_row = reg_ 7 in
  let count = reg_ 8 and in_burst = reg_ 4 and drq = reg_ 1 and in_flight = reg_ 1 in
  let space = reg_ 6 and after_fa = reg_ 1 and stop_next = reg_ 1 and fifo_in = reg_ 5 in
  (* the buffer on screen, and whether it holds the row being scanned *)
  let screen_buf = reg_ 1 and shown = reg_ 1 in
  (* the field attribute in effect and the one at the start of the row, the end of row and end of
     screen codes, and the place in the FIFO *)
  let attr = reg_ 6 and row_attr = reg_ 6 in
  let end_of_row = reg_ 1 and screen_ends = reg_ 1 and end_of_screen = reg_ 1 in
  let fifo_out = reg_ 4 in
  let v = Always.Variable.value in
  (* the programmed geometry, each end as its last index *)
  let last_character = uresize (v p1).:[6, 0] 8 in
  let characters = last_character +:. 1 in
  let last_column = last_character +: sll (uresize (v p4).:[3, 0] 8 +:. 1) 1 in
  let last_line = (v p3).:[3, 0] in
  let last_shown = uresize (v p2).:[5, 0] 7 in
  let last_row = last_shown +: uresize (v p2).:[7, 6] 7 +:. 1 in
  let underline = (v p3).:[7, 4] in
  let offset_counter = (v p4).:(7) and visible_attributes = (v p4).:(6) in
  let cursor_steady = (v p4).:(5) and cursor_underline = (v p4).:(4) in
  let burst_length = mux (v burst_code).:[1, 0] (List.map (of_int ~width:4) [ 0; 1; 3; 7 ]) in
  let burst_space =
    let n = (v burst_code).:[4, 2] in
    mux2 (n ==:. 0) (zero 6) ((n @: zero 3) -:. 1)
  in
  (* the raster *)
  let advance = i.tick &: v programmed &: ~:(v preset) in
  let end_column = v column >=: last_column in
  let row_ends = advance &: end_column &: (v line >=: last_line) in
  let field_ends = row_ends &: (v row >=: last_row) in
  let next_row = mux2 (v row >=: last_row) (zero 7) (v row +:. 1) in
  let next_field = mux2 (v row >=: last_row) (v field +:. 1) (v field) in
  let enters_shown = row_ends &: (next_row <=: last_shown) in
  let enters_retrace = row_ends &: (next_row ==: last_shown +:. 1) in
  let enters_last = row_ends &: (next_row ==: last_row) in
  let underruns = enters_shown &: v pending &: ~:(v filled) in
  let shows = enters_shown &: v pending &: v filled in
  let frame = if frame_interrupt then enters_shown &: (next_row ==: last_shown) &: v ie else gnd in
  (* a byte of the fill *)
  let accept = i.xfer &: v pending &: ~:(v filled) in
  let to_fifo = v after_fa in
  let store = accept &: ~:to_fifo in
  let field_attribute byte = byte.:[7, 6] ==:. 2 in
  let special byte = byte.:[7, 2] ==:. 0x3c in
  let character_attribute byte = byte.:[7, 6] ==:. 3 &: ~:(special byte) in
  let opens_fifo = store &: ~:visible_attributes &: field_attribute i.data in
  let count' = mux2 store (v count +:. 1) (v count) in
  let row_full = count' >=: characters &: ~:opens_fifo in
  let burst_ends = v in_burst >=: burst_length in
  let stop_code = store &: special i.data &: i.data.:(0) in
  let fill_ends = v stop_next |: row_full |: (stop_code &: (burst_ends |: row_full)) in
  let last_byte =
    burst_ends |: v stop_next
    |: mux2 (v after_fa) (v count >=: characters) (v count +:. 1 >=: characters)
  in
  let drop = v drq &: i.dack &: last_byte in
  let raise_ = v pending &: ~:(v filled) &: ~:(v drq) &: ~:(v in_flight) &: (v space ==:. 0) in
  let fifo_full = v fifo_in ==:. fifo in
  let fifo_slot = mux2 fifo_full (zero 4) (v fifo_in).:[3, 0] in
  let row_data =
    (multiport_memory (2 * row_buffer)
       ~write_ports:
         [|
           {
             Write_port.write_clock = i.clock;
             write_address = v fill_buf @: (v count).:[6, 0];
             write_enable = store;
             write_data = i.data;
           };
         |]
       ~read_addresses:[| v screen_buf @: (v column).:[6, 0] |]).(0)
  in
  let fifo_data =
    (multiport_memory (2 * fifo)
       ~write_ports:
         [|
           {
             Write_port.write_clock = i.clock;
             write_address = v fill_buf @: fifo_slot;
             write_enable = accept &: to_fifo;
             write_data = i.data.:[6, 0];
           };
         |]
       ~read_addresses:[| v screen_buf @: v fifo_out |]).(0)
  in
  (* the scan of the position *)
  let displayed = v row <=: last_shown &: (v column <=: last_character) in
  let lit = displayed &: v shown &: v ve &: ~:(v end_of_screen) in
  let reads = lit &: ~:(v end_of_row) in
  let attribute_here = reads &: field_attribute row_data in
  let special_here = lit &: special row_data &: (reads |: row_data.:(1)) in
  let blank_code =
    v end_of_row |: special_here
    |: (reads &: character_attribute row_data)
    |: (attribute_here &: visible_attributes)
  in
  let on = lit &: ~:blank_code in
  let effective = mux2 attribute_here row_data.:[5, 0] (v attr) in
  let attr_underline = effective.:(5) and attr_reverse = effective.:(4) in
  let attr_blink = effective.:(1) and attr_highlight = effective.:(0) in
  let underline_line = v line ==: underline in
  let blank_line = underline.:(3) &: (v line ==:. 0 |: (v line ==: last_line)) in
  let blinked = attr_blink &: (v field).:(4) in
  let cursor =
    lit
    &: (v column ==: v cursor_column)
    &: (v row ==: v cursor_row)
    &: (cursor_steady |: ~:((v field).:(3)))
  in
  let character =
    mux2 (attribute_here &: ~:visible_attributes) fifo_data row_data.:[6, 0] &: repeat on 7
  in
  let scan =
    {
      Scan.strobe = advance &: displayed;
      field = v field;
      row = v row;
      line = v line;
      column = v column;
      char = character;
      attr = effective &: repeat lit 6;
      vsp = ~:on |: blank_line |: blinked;
      lten = on &: attr_underline |: (cursor &: cursor_underline) &: underline_line;
      rvv = (on &: attr_reverse) ^: (cursor &: ~:cursor_underline);
      hlgt = on &: attr_highlight;
      cursor;
    }
  in
  (* the registers *)
  let command = i.write &: i.a0 and parameter = i.write &: ~:(i.a0) in
  let code = i.wdata.:[7, 5] in
  let is c = command &: (code ==:. c) in
  let parameter_of t n = parameter &: (v target ==:. t) &: (v expected ==:. n) in
  let flag bit value = sll (uresize value 8) bit in
  let status =
    flag ie_bit (v ie)
    |: flag ir_bit (v ir)
    |: flag ic_bit (v ic)
    |: flag ve_bit (v ve)
    |: flag du_bit (v du)
    |: flag fo_bit (v fo)
  in
  let status_read = i.read &: i.a0 and pen_read = i.read &: ~:(i.a0) in
  let abandon = Always.[ pending <--. 0; drq <--. 0; shown <--. 0; stopped <--. 0 ] in
  let new_field = Always.[ attr <--. 0; row_attr <--. 0; end_of_screen <--. 0 ] in
  let start_fill ~buf ~field:f ~row:r =
    Always.
      [
        pending <--. 1;
        filled <--. 0;
        fill_buf <-- buf;
        fill_field <-- f;
        fill_row <-- r;
        count <--. 0;
        in_burst <--. 0;
        drq <--. 1;
        in_flight <--. 0;
        space <--. 0;
        after_fa <--. 0;
        stop_next <--. 0;
        fifo_in <--. 0;
      ]
  in
  let screen' = mux2 shows (v fill_buf) (v screen_buf) in
  Always.(
    compile
      [
        when_ status_read [ ir <--. 0; ic <--. 0; du <--. 0; fo <--. 0 ];
        (* the raster and the scan *)
        when_ advance
          [
            column <-- mux2 end_column (zero 8) (v column +:. 1);
            when_ end_column [ line <-- mux2 row_ends (zero 4) (v line +:. 1) ];
            when_ row_ends [ row <-- next_row; field <-- next_field ];
            when_ attribute_here
              [
                attr <-- row_data.:[5, 0];
                when_ ~:visible_attributes [ fifo_out <-- v fifo_out +:. 1 ];
              ];
            when_ special_here [ end_of_row <--. 1; when_ row_data.:(1) [ screen_ends <--. 1 ] ];
            when_ end_column
              [
                end_of_row <--. 0;
                screen_ends <--. 0;
                fifo_out <--. 0;
                if_ row_ends
                  [ row_attr <-- v attr; when_ (v screen_ends) [ end_of_screen <--. 1 ] ]
                  [ attr <-- v row_attr ];
              ];
          ];
        (* the fill *)
        when_ (i.tick &: ~:(v drq) &: (v space <>:. 0)) [ space <-- v space -:. 1 ];
        when_ raise_ [ drq <--. 1 ];
        when_ drop [ drq <--. 0; in_flight <--. 1; space <-- burst_space ];
        when_ accept
          [
            count <-- count';
            in_burst <-- mux2 burst_ends (zero 4) (v in_burst +:. 1);
            in_flight <--. 0;
            (* the row was not full after all: its last position opened the FIFO *)
            when_ ~:burst_ends [ space <--. 0 ];
            after_fa <-- opens_fifo;
            when_ to_fifo [ fifo_in <-- uresize fifo_slot 5 +:. 1; when_ fifo_full [ fo <--. 1 ] ];
            stop_next <-- (stop_code &: ~:fill_ends);
            when_ (stop_code &: i.data.:(1)) [ stopped <--. 1 ];
            when_ fill_ends [ filled <--. 1; drq <--. 0 ];
          ];
        (* the rows *)
        when_ enters_shown
          [
            screen_buf <-- screen';
            shown <-- shows;
            pending <--. 0;
            drq <--. 0;
            when_ underruns [ du <--. 1; stopped <--. 1 ];
            when_
              (v enabled &: ~:(v stopped) &: ~:underruns &: (next_row <: last_shown))
              (start_fill ~buf:~:screen' ~field:next_field ~row:(next_row +:. 1));
          ];
        when_ enters_retrace ([ shown <--. 0; stopped <--. 0 ] @ new_field);
        when_
          (enters_last &: v enabled &: (enters_retrace |: ~:(v stopped)))
          (start_fill ~buf:~:(v screen_buf) ~field:(v field +:. 1) ~row:(zero 7));
        when_ (v resume)
          [
            resume <--. 0;
            when_ (v enabled)
              (start_fill ~buf:~:(v screen_buf) ~field:(v field +:. 1) ~row:(zero 7));
          ];
        when_ frame [ ir <--. 1 ];
        (* the commands *)
        when_ command
          [
            when_ (v expected <>:. 0) [ ic <--. 1 ];
            expected <--. 0;
            target <--. no_parameters;
            light_pen <--. 0;
            when_ (v preset) [ preset <--. 0; resume <--. 1 ];
          ];
        when_ (is reset_command)
          ([ expected <--. 4; target <--. screen_parameters; ie <--. 0; ve <--. 0; ir <--. 0 ]
          @ [ enabled <--. 0; resume <--. 0 ]
          @ abandon);
        when_ (is start_display)
          [ burst_code <-- i.wdata.:[4, 0]; ie <--. 1; ve <--. 1; enabled <--. 1 ];
        when_ (is stop_display) [ ve <--. 0 ];
        when_ (is read_light_pen) [ light_pen <--. 2 ];
        when_ (is load_cursor) [ expected <--. 2; target <--. cursor_parameters ];
        when_ (is enable_interrupt) [ ie <--. 1 ];
        when_ (is disable_interrupt) [ ie <--. 0 ];
        when_ (is preset_counters)
          ([ preset <--. 1; resume <--. 0; row <-- last_row; line <--. 0; column <--. 0 ]
          @ [ end_of_row <--. 0; screen_ends <--. 0; fifo_out <--. 0 ]
          @ abandon @ new_field);
        when_ parameter [ if_ (v expected ==:. 0) [ ic <--. 1 ] [ expected <-- v expected -:. 1 ] ];
        when_ (parameter_of screen_parameters 4) [ p1 <-- i.wdata ];
        when_ (parameter_of screen_parameters 3) [ p2 <-- i.wdata ];
        when_ (parameter_of screen_parameters 2) [ p3 <-- i.wdata ];
        when_ (parameter_of screen_parameters 1) [ p4 <-- i.wdata; programmed <--. 1 ];
        when_ (parameter_of cursor_parameters 2) [ cursor_column <-- i.wdata ];
        when_ (parameter_of cursor_parameters 1) [ cursor_row <-- i.wdata.:[6, 0] ];
        when_ pen_read
          [ if_ (v light_pen ==:. 0) [ ic <--. 1 ] [ light_pen <-- v light_pen -:. 1 ] ];
      ]);
  {
    O.rdata = mux2 i.a0 status (zero 8);
    drq = v drq;
    scan;
    fill = { Fill.buf = v fill_buf; field = v fill_field; row = v fill_row };
    lc = mux2 offset_counter (mux2 (v line ==:. 0) last_line (v line -:. 1)) (v line);
    hrtc = v column >: last_character;
    vrtc = v row >: last_shown;
    frame = field_ends;
    underrun = underruns;
    unsupported =
      parameter_of screen_parameters 4
      &: (i.wdata.:(7) |: (i.wdata.:[6, 0] >=:. 80))
      |: (store &: character_attribute i.data);
  }
