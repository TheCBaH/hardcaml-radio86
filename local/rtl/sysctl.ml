(* The system controller between the CPU pins and a system bus, as an Intel 8228: the status word on the
   data bus at SYNC is latched, and the bus strobes are DBIN or WR gated by it. Memory and I/O reads
   follow DBIN, writes follow WR (the 8228's timing, not the 8238's advanced write). *)
open Hardcaml
open Signal

module O = struct
  type 'a t = {
    memr_n : 'a;
    memw_n : 'a;
    ior_n : 'a;
    iow_n : 'a;
    inta_n : 'a;
    m1 : 'a;
    stack_cyc : 'a;
    halt_ack : 'a;
    bus_en : 'a;  (** low while HLDA hands the address and data buses to another master *)
  }
  [@@deriving hardcaml]
end

(* status word bits *)
let inta = 0
let stack = 2
let hlta = 3
let out = 4
let m1 = 5
let inp = 6
let memr = 7

let create ~clock ~tick ~rst_in ~sync ~dbin ~wr_n ~hlda ~d =
  let spec = Reg_spec.create ~clock ~clear:rst_in () in
  (* the latch keeps the bits the strobes use; WO is implied by WR *)
  let bit n = reg spec ~enable:(tick &: sync) d.:(n) in
  let wr = ~:wr_n and is_out = bit out in
  {
    O.memr_n = ~:(dbin &: bit memr);
    memw_n = ~:(wr &: ~:is_out);
    ior_n = ~:(dbin &: bit inp);
    iow_n = ~:(wr &: is_out);
    inta_n = ~:(dbin &: bit inta);
    m1 = bit m1;
    stack_cyc = bit stack;
    halt_ack = bit hlta;
    bus_en = ~:hlda;
  }
