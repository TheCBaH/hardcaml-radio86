(* The 8275 as far as the monitor's boot needs it: Reset with its four parameters, Start Display,
   which enables the interrupt flag, the status read, and a raster counter for the programmed
   geometry, advanced by the character clock enable [tick]. Load Cursor's two parameters are taken
   and dropped. Other commands, other parameter bytes and light pen reads are flagged.

   IR is set at the start of the last displayed row if IE: with the monitor's 30 rows of 10 lines, at
   scan line 290. A status read returns IR and clears it as the read commits; a read and a setting on
   the same clock return the old value and leave IR set.

   The raster runs from RESET on: a Reset command does not stop the retrace counters, which wrap
   where they reach or pass the programmed ends. *)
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
  }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t = {
    rdata : 'a; [@bits 8]
    column : 'a; [@bits 8]  (** the raster: character, line of the row, row of the field *)
    line : 'a; [@bits 4]
    row : 'a; [@bits 7]
    unsupported : 'a;
  }
  [@@deriving hardcaml]
end

(* the command codes, in the top three bits *)
let reset_command = 0
let start_display = 1
let load_cursor = 4

(* status bits *)
let ie_bit = 6
let ir_bit = 5
let ve_bit = 2

(** With [frame_interrupt] false IR is never set. *)
let create ?(frame_interrupt = true) (i : t I.t) =
  let spec = Reg_spec.create ~clock:i.clock ~clear:i.rst_in () in
  let reg_ w = Always.Variable.reg ~width:w spec in
  let p1 = reg_ 8 and p2 = reg_ 8 and p3 = reg_ 8 and p4 = reg_ 8 in
  let expected = reg_ 3 and geometry = reg_ 1 in
  let ie = reg_ 1 and ve = reg_ 1 and ir = reg_ 1 in
  let column = reg_ 8 and line = reg_ 4 and row = reg_ 7 in
  let v = Always.Variable.value in
  let command = i.write &: i.a0 and parameter = i.write &: ~:(i.a0) in
  let code = i.wdata.:[7, 5] in
  let is c = command &: (code ==:. c) in
  (* the programmed geometry: characters of a line with the horizontal retrace, lines of a row, rows
     displayed and rows of a field with the vertical retrace, each as its last index *)
  let last_column = uresize (v p1).:[6, 0] 8 +: sll (uresize (v p4).:[3, 0] 8 +:. 1) 1 in
  let last_line = (v p3).:[3, 0] in
  let last_shown = uresize (v p2).:[5, 0] 7 in
  let last_row = last_shown +: uresize (v p2).:[7, 6] 7 +:. 1 in
  let end_column = v column >=: last_column in
  let end_row = end_column &: (v line >=: last_line) in
  let next_row = mux2 (v row >=: last_row) (zero 7) (v row +:. 1) in
  let frame =
    if frame_interrupt then i.tick &: end_row &: (next_row ==: last_shown) &: v ie else gnd
  in
  let status =
    List.fold_left
      (fun s (bit, flag) -> s |: sll (uresize flag 8) bit)
      (zero 8)
      [ (ie_bit, v ie); (ir_bit, v ir); (ve_bit, v ve) ]
  in
  let known = is reset_command |: is start_display |: is load_cursor in
  Always.(
    compile
      [
        when_ i.tick
          [
            column <-- mux2 end_column (zero 8) (v column +:. 1);
            when_ end_column [ line <-- mux2 end_row (zero 4) (v line +:. 1) ];
            when_ end_row [ row <-- next_row ];
          ];
        when_ (i.read &: i.a0) [ ir <--. 0 ];
        when_ frame [ ir <--. 1 ];
        when_ command [ expected <--. 0 ];
        when_ (is reset_command)
          [ expected <--. 4; geometry <--. 1; ie <--. 0; ve <--. 0; ir <--. 0 ];
        when_ (is start_display) [ ie <--. 1; ve <--. 1 ];
        when_ (is load_cursor) [ expected <--. 2; geometry <--. 0 ];
        when_
          (parameter &: (v expected <>:. 0))
          [
            expected <-- v expected -:. 1;
            when_ (v geometry)
              [
                when_ (v expected ==:. 4) [ p1 <-- i.wdata ];
                when_ (v expected ==:. 3) [ p2 <-- i.wdata ];
                when_ (v expected ==:. 2) [ p3 <-- i.wdata ];
                when_ (v expected ==:. 1) [ p4 <-- i.wdata ];
              ];
          ];
      ]);
  {
    O.rdata = mux2 i.a0 status (zero 8);
    column = v column;
    line = v line;
    row = v row;
    unsupported = command &: ~:known |: (parameter &: (v expected ==:. 0)) |: (i.read &: ~:(i.a0));
  }
