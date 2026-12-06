(* An 8255 in mode 0: ports A, B and C at A1:A0 = 0-2 and the control register at 3. A control word
   with bit 7 set is a mode word: bits 4 and 3 make port A and the upper half of port C inputs, bits 1
   and 0 port B and the lower half of port C, and the three output latches are cleared. With bit 7
   clear it sets the bit of port C's latch that bits 3-1 name to bit 0. RESET makes every port an
   input and clears the latches. The pins of a port are its latch where it is an output and what is
   applied from outside where it is an input; a read gives the pins.

   Modes 1 and 2 (bits 6, 5 and 2 of a mode word) and reads of the control register are not modelled
   and are flagged: such a mode word still sets the directions, and the control register reads ff. *)
open Hardcaml
open Signal

module I = struct
  type 'a t = {
    clock : 'a;
    rst_in : 'a;
    read : 'a;  (** a strobe: a read commits *)
    write : 'a;  (** a strobe: a write commits *)
    a : 'a; [@bits 2]
    wdata : 'a; [@bits 8]
    pa_in : 'a; [@bits 8]  (** applied to the pins from outside *)
    pb_in : 'a; [@bits 8]
    pc_in : 'a; [@bits 8]
  }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t = {
    rdata : 'a; [@bits 8]
    pa : 'a; [@bits 8]  (** the pins *)
    pb : 'a; [@bits 8]
    pc : 'a; [@bits 8]
    unsupported : 'a;
  }
  [@@deriving hardcaml]
end

let port_a = 0
let port_b = 1
let port_c = 2
let control = 3

let create (i : t I.t) =
  let spec = Reg_spec.create ~clock:i.clock ~clear:i.rst_in () in
  let to_control = i.write &: (i.a ==:. control) in
  let mode = to_control &: i.wdata.:(7) in
  let bit_command = to_control &: ~:(i.wdata.:(7)) in
  let to_port p = i.write &: (i.a ==:. p) in
  let output direction = reg spec ~enable:mode ~:(i.wdata.:(direction)) in
  let latch p = reg spec ~enable:(to_port p |: mode) (mux2 mode (zero 8) i.wdata) in
  let latch_c =
    reg_fb spec ~width:8 ~f:(fun c ->
        let bit = binary_to_onehot i.wdata.:[3, 1] in
        mux2 mode (zero 8)
        @@ mux2 (to_port port_c) i.wdata
        @@ mux2 bit_command (mux2 i.wdata.:(0) (c |: bit) (c &: ~:bit)) c)
  in
  let pins ~out latch applied = mux2 out latch applied in
  let pa = pins ~out:(output 4) (latch port_a) i.pa_in in
  let pb = pins ~out:(output 1) (latch port_b) i.pb_in in
  let pc =
    pins ~out:(output 3) latch_c.:[7, 4] i.pc_in.:[7, 4]
    @: pins ~out:(output 0) latch_c.:[3, 0] i.pc_in.:[3, 0]
  in
  let other_mode = mode &: (i.wdata.:(6) |: i.wdata.:(5) |: i.wdata.:(2)) in
  {
    O.rdata = mux i.a [ pa; pb; pc; ones 8 ];
    pa;
    pb;
    pc;
    unsupported = other_mode |: (i.read &: (i.a ==:. control));
  }
