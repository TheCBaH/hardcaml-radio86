(* PPI 1 as far as the monitor's boot needs it, with no keyboard: port B reads ff (no key down), port C
   reads its inputs idle (RUS/LAT, which is active low, US, SS and the tape high) over the low half of
   its output latch. A write to port C sets the latch and a mode word clears it; other writes are
   accepted and do nothing. *)
open Hardcaml
open Signal

module I = struct
  type 'a t = {
    clock : 'a;
    rst_in : 'a;
    write : 'a;  (** a strobe: a write commits *)
    a : 'a; [@bits 2]
    wdata : 'a; [@bits 8]
  }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t = { rdata : 'a [@bits 8] } [@@deriving hardcaml]
end

let port_c = 2
let control = 3

let create (i : t I.t) =
  let to_latch = i.write &: (i.a ==:. port_c) in
  let mode = i.write &: (i.a ==:. control) &: i.wdata.:(7) in
  let latch =
    reg
      (Reg_spec.create ~clock:i.clock ~clear:i.rst_in ())
      ~enable:(to_latch |: mode)
      (mux2 mode (zero 4) i.wdata.:[3, 0])
  in
  { O.rdata = mux2 (i.a ==:. port_c) (ones 4 @: latch) (ones 8) }
