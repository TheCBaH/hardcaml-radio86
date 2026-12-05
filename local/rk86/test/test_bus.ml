(* The bus alone: pins and a second master driven by hand, memory and devices that answer constants. *)
open Hardcaml
open Signal
module Bus = Rk86.Bus

module O = struct
  type 'a t = {
    bus : 'a Bus.O.t;
    mem_read : 'a;
    ram_write : 'a;
    ppi_write : 'a;
    crtc_read : 'a;
    crtc_write : 'a;
    dmac_write : 'a;
  }
  [@@deriving hardcaml]
end

(* the answers: RAM 11, ROM 22, PPI 33, CRTC the constant of [crtc] *)
let create crtc (i : _ Bus.I.t) =
  let req = ref None in
  let byte v = of_int ~width:8 v in
  let bus =
    Bus.create i ~devices:(fun r ->
        req := Some r;
        { Bus.Data.ram = byte 0x11; rom = byte 0x22; ppi = byte 0x33; crtc })
  in
  let r = Option.get !req in
  {
    O.bus;
    mem_read = r.mem_read;
    ram_write = r.ram_write;
    ppi_write = r.ppi_write;
    crtc_read = r.crtc_read;
    crtc_write = r.crtc_write;
    dmac_write = r.dmac_write;
  }

module I = struct
  type 'a t = { bus : 'a Bus.I.t; status : 'a [@bits 8] } [@@deriving hardcaml]
end

module Sim = Cyclesim.With_interface (I) (O)

let start () =
  let sim = Sim.create (fun (i : _ I.t) -> create i.status i.bus) in
  let i = Cyclesim.inputs sim and o = Cyclesim.outputs ~clock_edge:Before sim in
  i.bus.pins.wr_n := Bits.vdd;
  i.bus.ready := Bits.vdd;
  i.status := Bits.of_int ~width:8 0x44;
  (sim, i, o)

let set r v = r := Bits.of_int ~width:(Bits.width !r) v
let get r = Bits.to_int !r

let describe (o : Bits.t ref O.t) =
  let c = o.bus.commit in
  let strobes =
    List.filter_map
      (fun (name, r) -> if get r = 1 then Some name else None)
      [
        ("ram_write", o.ram_write);
        ("ppi_write", o.ppi_write);
        ("crtc_read", o.crtc_read);
        ("crtc_write", o.crtc_write);
        ("dmac_write", o.dmac_write);
        ("unsupported", o.bus.unsupported);
      ]
  in
  let commit =
    if get c.bus_commit = 0 then "-"
    else
      Printf.sprintf "%s %04x %02x %s"
        (if get c.bus_write = 1 then "w" else "r")
        (get c.bus_addr) (get c.bus_data)
        (if get c.bus_owner = 1 then "dma" else "cpu")
  in
  String.concat " " (commit :: strobes)

(* one master clock, with its commit and strobes *)
let clock ?(label = "") (sim, _, o) =
  Cyclesim.cycle sim;
  Printf.printf "%-28s di=%02x %s\n" label (get o.O.bus.cpu_di) (describe o)

let%expect_test "bus_decode" =
  List.iter
    (fun a ->
      let ((_, i, _) as s) = start () in
      set i.bus.pins.a a;
      set i.bus.pins.dout 0x5a;
      set i.bus.tick 1;
      set i.bus.pins.dbin 1;
      clock s ~label:(Printf.sprintf "read %04x" a);
      set i.bus.pins.dbin 0;
      set i.bus.pins.wr_n 0;
      clock s ~label:(Printf.sprintf "write %04x" a))
    [ 0x0000; 0x7fff; 0x8001; 0x9fff; 0xa000; 0xa002; 0xbffc; 0xc001; 0xe004; 0xf000; 0xffff ];
  [%expect
    {|
    read 0000                    di=22 r 0000 22 cpu
    write 0000                   di=22 w 0000 5a cpu ram_write
    read 7fff                    di=11 r 7fff 11 cpu
    write 7fff                   di=11 w 7fff 5a cpu ram_write
    read 8001                    di=33 r 8001 33 cpu
    write 8001                   di=33 w 8001 5a cpu ppi_write
    read 9fff                    di=33 r 9fff 33 cpu
    write 9fff                   di=33 w 9fff 5a cpu ppi_write
    read a000                    di=ff r a000 ff cpu unsupported
    write a000                   di=ff w a000 5a cpu
    read a002                    di=ff r a002 ff cpu
    write a002                   di=ff w a002 5a cpu
    read bffc                    di=ff r bffc ff cpu unsupported
    write bffc                   di=ff w bffc 5a cpu
    read c001                    di=44 r c001 44 cpu crtc_read
    write c001                   di=44 w c001 5a cpu crtc_write
    read e004                    di=ff r e004 ff cpu
    write e004                   di=ff w e004 5a cpu dmac_write
    read f000                    di=22 r f000 22 cpu
    write f000                   di=22 w f000 5a cpu dmac_write
    read ffff                    di=22 r ffff 22 cpu
    write ffff                   di=22 w ffff 5a cpu dmac_write
    |}]

let%expect_test "bus_commit_strobe" =
  let ((_, i, _) as s) = start () in
  set i.bus.pins.a 0xc001;
  set i.bus.pins.dbin 1;
  clock s ~label:"read, between ticks";
  set i.bus.tick 1;
  set i.bus.ready 0;
  clock s ~label:"read, tick, not ready";
  set i.bus.rst_in 1;
  set i.bus.ready 1;
  clock s ~label:"read under reset";
  set i.bus.rst_in 0;
  clock s ~label:"read accepted";
  set i.bus.tick 0;
  set i.bus.pins.dbin 0;
  set i.status 0x00;
  clock s ~label:"the device moves on";
  set i.bus.pins.a 0x1234;
  set i.bus.pins.dout 0x5a;
  set i.bus.pins.wr_n 0;
  set i.bus.pins.wait_ 1;
  set i.bus.tick 1;
  clock s ~label:"write, TW";
  set i.bus.pins.wait_ 0;
  set i.bus.rst_in 1;
  clock s ~label:"write under reset";
  set i.bus.rst_in 0;
  clock s ~label:"write completes";
  let m = i.bus.master in
  set m.dma_a 0x76d0;
  set m.dma_dout 0xa7;
  set m.dma_read 1;
  set m.dma_xfer 1;
  clock s ~label:"xfer without ownership";
  set m.owner_dma 1;
  set m.dma_xfer 0;
  clock s ~label:"owned: the CPU is masked";
  set m.dma_xfer 1;
  clock s ~label:"master read";
  set m.dma_read 0;
  set m.dma_write 1;
  clock s ~label:"master write";
  set m.dma_a 0xc001;
  set m.dma_write 0;
  set m.dma_read 1;
  clock s ~label:"master read of a device";
  set i.bus.rst_in 1;
  clock s ~label:"master under reset";
  [%expect
    {|
    read, between ticks          di=44 -
    read, tick, not ready        di=44 -
    read under reset             di=44 -
    read accepted                di=44 r c001 44 cpu crtc_read
    the device moves on          di=44 -
    write, TW                    di=44 -
    write under reset            di=44 -
    write completes              di=00 w 1234 5a cpu ram_write
    xfer without ownership       di=00 w 1234 5a cpu ram_write
    owned: the CPU is masked     di=00 -
    master read                  di=00 r 76d0 11 dma
    master write                 di=00 w 76d0 a7 dma ram_write
    master read of a device      di=00 r c001 00 dma
    master under reset           di=00 -
    |}]

let%expect_test "bus_shadow" =
  let ((_, i, _) as s) = start () in
  let read a =
    set i.bus.pins.a a;
    set i.bus.tick 1;
    set i.bus.pins.wr_n 1;
    set i.bus.pins.dbin 1;
    clock s ~label:(Printf.sprintf "read %04x" a);
    set i.bus.pins.dbin 0
  in
  let write a =
    set i.bus.pins.a a;
    set i.bus.pins.wr_n 0;
    clock s ~label:(Printf.sprintf "write %04x" a)
  in
  read 0x0000;
  read 0x0fff;
  read 0x1000;
  write 0x0000;
  write 0xf000;
  read 0xf000;
  read 0x0000;
  set i.bus.rst_in 1;
  clock s ~label:"reset";
  set i.bus.rst_in 0;
  read 0x0000;
  [%expect
    {|
    read 0000                    di=22 r 0000 22 cpu
    read 0fff                    di=22 r 0fff 22 cpu
    read 1000                    di=11 r 1000 11 cpu
    write 0000                   di=11 w 0000 00 cpu ram_write
    write f000                   di=11 w f000 00 cpu dmac_write
    read f000                    di=22 r f000 22 cpu
    read 0000                    di=11 r 0000 11 cpu
    reset                        di=11 -
    read 0000                    di=22 r 0000 22 cpu
    |}]
