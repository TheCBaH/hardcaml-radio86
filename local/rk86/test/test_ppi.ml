(* The 8255 alone, and PPI 1 of the machine under a synthetic program, read back through the trace
   profile. *)
open Hardcaml
module Ppi = Rk86.Ppi
module Sim = Cyclesim.With_interface (Ppi.I) (Ppi.O)

type t = {
  sim : (Bits.t ref Ppi.I.t, Bits.t ref Ppi.O.t) Cyclesim.t;
  i : Bits.t ref Ppi.I.t;
  o : Bits.t ref Ppi.O.t;
}

let get = Rig.get
let set = Rig.set

(* the pins driven from outside differ port by port *)
let start () =
  let sim = Sim.create Ppi.create in
  let i = Cyclesim.inputs sim in
  set i.pa_in 0xa1;
  set i.pb_in 0xb2;
  set i.pc_in 0xc3;
  { sim; i; o = Cyclesim.outputs ~clock_edge:Before sim }

let clock t = Cyclesim.cycle t.sim

(* a write that commits on one clock; whether it was flagged *)
let write t a byte =
  set t.i.a a;
  set t.i.wdata byte;
  set t.i.write 1;
  clock t;
  let flagged = get t.o.unsupported = 1 in
  set t.i.write 0;
  flagged

let read t a =
  set t.i.a a;
  set t.i.read 1;
  clock t;
  set t.i.read 0;
  (get t.o.rdata, get t.o.unsupported = 1)

let show t what =
  clock t;
  let byte a = fst (read t a) in
  Printf.printf "%-28s pins %02x %02x %02x, reads %02x %02x %02x\n" what (get t.o.pa) (get t.o.pb)
    (get t.o.pc) (byte 0) (byte 1) (byte 2)

let latches t a b c =
  ignore (write t Ppi.port_a a);
  ignore (write t Ppi.port_b b);
  ignore (write t Ppi.port_c c)

let%expect_test "ppi_mode_0" =
  let t = start () in
  show t "reset: all inputs";
  latches t 0x11 0x22 0x33;
  show t "writes to inputs";
  (* 8a: A out, B in, C upper in, C lower out *)
  ignore (write t Ppi.control 0x8a);
  show t "mode 8a clears the latches";
  latches t 0x11 0x22 0x33;
  show t "written";
  ignore (write t Ppi.control 0x91);
  latches t 0x44 0x55 0x66;
  show t "mode 91: A, C lower in";
  ignore (write t Ppi.control 0x80);
  show t "mode 80: all outputs";
  latches t 0x77 0x88 0x99;
  show t "written";
  set t.i.rst_in 1;
  clock t;
  set t.i.rst_in 0;
  show t "reset again";
  [%expect
    {|
    reset: all inputs            pins a1 b2 c3, reads a1 b2 c3
    writes to inputs             pins a1 b2 c3, reads a1 b2 c3
    mode 8a clears the latches   pins 00 b2 c0, reads 00 b2 c0
    written                      pins 11 b2 c3, reads 11 b2 c3
    mode 91: A, C lower in       pins a1 55 63, reads a1 55 63
    mode 80: all outputs         pins 00 00 00, reads 00 00 00
    written                      pins 77 88 99, reads 77 88 99
    reset again                  pins a1 b2 c3, reads a1 b2 c3
    |}]

let%expect_test "ppi_bit_set_reset" =
  let t = start () in
  ignore (write t Ppi.control 0x80);
  let command c =
    let flagged = write t Ppi.control c in
    clock t;
    Printf.printf "%02x: port c %02x%s\n" c (get t.o.pc) (if flagged then ", flagged" else "")
  in
  List.iter command [ 0x01; 0x07; 0x0f; 0x0d; 0x06; 0x00; 0x7f; 0x0e ];
  Printf.printf "ports a and b untouched: %02x %02x\n" (get t.o.pa) (get t.o.pb);
  (* bit 5 of an input half: the pins stay as applied *)
  ignore (write t Ppi.control 0x88);
  command 0x0b;
  command 0x03;
  [%expect
    {|
    01: port c 01
    07: port c 09
    0f: port c 89
    0d: port c c9
    06: port c c1
    00: port c c0
    7f: port c c0
    0e: port c 40
    ports a and b untouched: 00 00
    0b: port c c0
    03: port c c2
    |}]

let%expect_test "ppi_unsupported" =
  let t = start () in
  let mode m =
    let flagged = write t Ppi.control m in
    clock t;
    Printf.printf "mode %02x: flagged %b\n" m flagged
  in
  List.iter mode [ 0x8a; 0x9b; 0xa0; 0xc0; 0x84 ];
  List.iter
    (fun a ->
      let v, flagged = read t a in
      Printf.printf "read %d: %02x, flagged %b\n" a v flagged)
    [ 0; 1; 2; 3 ];
  [%expect
    {|
    mode 8a: flagged false
    mode 9b: flagged false
    mode a0: flagged true
    mode c0: flagged true
    mode 84: flagged true
    read 0: 00, flagged false
    read 1: 00, flagged false
    read 2: 00, flagged false
    read 3: ff, flagged true
    |}]

(* On the machine, with no key down and the tape input high:
     0000 jmp f803
     f803 mvi a,8a  f805 sta 8003  f808 mvi a,fe  f80a sta 8000  f80d lda 9ffd
     f810 mvi a,07  f812 sta 8003  f815 lda 8002  f818 jmp f818 *)
let program =
  Rig.rom
    "\xc3\x03\xf8\x3e\x8a\x32\x03\x80\x3e\xfe\x32\x00\x80\x3a\xfd\x9f\x3e\x07\x32\x03\x80\x3a\x02\x80\xc3\x18\xf8"

let%expect_test "ppi_on_the_top" =
  let flagged = ref 0 in
  let t = Rk86.Sim.create ~rom:program () in
  Rig.ticks t 120 ~each:(fun t -> if get t.o.unsupported <> 0 then incr flagged);
  Printf.printf "pins at the end %02x %02x %02x, flagged %d\n" (get t.o.obs_ppi_pa)
    (get t.o.obs_ppi_pb) (get t.o.obs_ppi_pc) !flagged;
  let capture = Rig.captured ~rom:program (fun t -> Rig.ticks t 120) in
  List.iter
    (function
      | Rk86_observe.Events.Ppi _ as e -> Option.iter print_endline (Rk86_observe.Events.to_text e)
      | _ -> ())
    capture.events;
  [%expect
    {|
    pins at the end fe ff f8, flagged 0
    @281 ppi w control d=8a pa=ff pb=ff pc=ff
    @461 ppi w a d=fe pa=00 pb=ff pc=f0
    @569 ppi r b d=ff pa=fe pb=ff pc=f0
    @758 ppi w control d=07 pa=fe pb=ff pc=f0
    @866 ppi r c d=f8 pa=fe pb=ff pc=f8
    |}]

(* mvi a,a4; sta 8003: group B in mode 1. lda a000: the ROM disk. hlt *)
let unmodelled = Rig.rom "\xc3\x03\xf8\x3e\xa4\x32\x03\x80\x3a\x00\xa0\x76"

let%expect_test "unsupported_in_the_capture" =
  let capture = Rig.captured ~rom:unmodelled (fun t -> Rig.ticks t 80) in
  List.iter
    (fun e ->
      match Rk86_observe.Events.to_text e with
      | Some text when List.mem "unsupported" (String.split_on_char ' ' text) -> print_endline text
      | _ -> ())
    capture.events;
  [%expect {|
    @281 unsupported ppi
    @389 unsupported bus
    |}]
