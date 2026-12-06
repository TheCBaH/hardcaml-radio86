(* The test top of the first Radio-86RK steps: the core, the bus, RAM, ROM, PPI 1 with the keyboard
   (the tape input is high), the DMA controller and the CRTC, with the CPU's T-state enable, which
   clocks the controller too, and the character clock divided from one 16 MHz clock. Channel 2 serves
   the CRTC; the DMA's peripheral of the other direction puts ff on the bus. READY (the CPU's; the
   controller's is tied high), HOLD, a second master, a second request of channel 2 and the keys held
   down are inputs, so a bench can stretch transfers, take the bus, drive the controller and type.
   The bench's HOLD and master come before the controller's: HLDA is the controller's only while
   [hold] is low. The [obs_] outputs and the commit record are what the trace profile binds
   (observatory/rk86/bindings.ml). *)
(* [Hardcaml.Ram] shadows it below *)
module Memory = Ram
open Hardcaml
open Signal
module Core = I8080_rtl.Core

let name = "rk86_top_min"

(* 16 MHz / 9 and / 12: the CPU's T-states and the CRTC's character clock *)
let cpu_divide = 9
let crtc_divide = 12

module I = struct
  type 'a t = {
    clock : 'a;
    rst_in : 'a;
    ready : 'a;
    hold : 'a;
    drq : 'a;  (** a bench's request of channel 2, beside the CRTC's *)
    master : 'a Bus.Master.t;
    keyboard : 'a Keyboard.Keys.t;
  }
  [@@deriving hardcaml]
end

(** The inputs of the simulation build. *)
module With_loader = struct
  type 'a t = { sys : 'a I.t; load : 'a Memory.Loader.t } [@@deriving hardcaml]
end

module Regs = struct
  type 'a t = {
    acc : 'a; [@bits 8]
    bc : 'a; [@bits 16]
    de : 'a; [@bits 16]
    hl : 'a; [@bits 16]
    sp : 'a; [@bits 16]
    pc : 'a; [@bits 16]
    wz : 'a; [@bits 16]
    z : 'a;
    s : 'a;
    p : 'a;
    c : 'a;
    ac : 'a;
  }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t = {
    pins : 'a Core.Pins.t;
    regs : 'a Regs.t;
    obs_tick : 'a;
    obs_cpu_di : 'a; [@bits 8]
    obs_ready : 'a;
    obs_hold : 'a;  (** HOLD as the CPU sees it *)
    obs_int : 'a;
    obs_shadow : 'a;
    obs_ppi_read : 'a;
    obs_ppi_write : 'a;
    obs_ppi_pa : 'a; [@bits 8]  (** the pins of PPI 1 *)
    obs_ppi_pb : 'a; [@bits 8]
    obs_ppi_pc : 'a; [@bits 8]
    obs_hrq : 'a;  (** the DMA controller's request, acknowledge and terminal count *)
    obs_dack : 'a; [@bits 4]
    obs_tc : 'a;
    obs_drq : 'a;  (** the CRTC's request *)
    scan : 'a Crtc.Scan.t; [@rtlprefix "obs_scan_"]
    fill : 'a Crtc.Fill.t; [@rtlprefix "obs_fill_"]
    obs_frame : 'a;
    obs_underrun : 'a;
    commit : 'a Bus.Commit.t;
    unsupported : 'a;
  }
  [@@deriving hardcaml]
end

(* high in the last of every [n] master clocks, counted from RESET *)
let enable ~clock ~rst_in n =
  let width = num_bits_to_represent (n - 1) in
  let count =
    reg_fb (Reg_spec.create ~clock ~clear:rst_in ()) ~width ~f:(fun c ->
        mux2 (c ==:. n - 1) (zero width) (c +:. 1))
  in
  count ==:. n - 1

(** [rom] stands for the 2 KiB monitor. [loader] is the simulation build's port into the RAM; without
    [frame_interrupt] the CRTC never reports a frame. *)
let create ?(rom = Roms.monitor) ?loader ?frame_interrupt (i : t I.t) =
  let clock = i.clock and rst_in = i.rst_in in
  let tick = enable ~clock ~rst_in cpu_divide in
  let character = enable ~clock ~rst_in crtc_divide in
  let di = wire 8 and read_data = wire 8 and ppi_read = wire 1 and ppi_write = wire 1 in
  let ppi = Ppi.O.Of_signal.wires () and dma = Dma.O.Of_signal.wires () in
  let crtc = Crtc.O.Of_signal.wires () in
  let hold = i.hold |: dma.hrq in
  let core = Core.create { Core.I.clock; tick; rst_in; ready = i.ready; hold; int_req = gnd; di } in
  let master =
    Bus.Master.Of_signal.mux2 i.master.owner_dma i.master (Dma.master dma ~data:(ones 8))
  in
  let bus =
    Bus.create { Bus.I.clock; rst_in; tick; ready = i.ready; pins = core.pins; master }
      ~devices:(fun r ->
        let ram =
          Memory.create ?loader
            {
              Memory.I.clock;
              addr = r.addr.:[Memory.address_bits - 1, 0];
              rd = r.mem_read;
              we = r.ram_write;
              wdata = r.wdata;
            }
        in
        let rom = Rom.create ~clock ~contents:rom ~rd:r.mem_read ~addr:r.addr.:[10, 0] in
        Crtc.O.Of_signal.assign crtc
          (Crtc.create ?frame_interrupt
             {
               Crtc.I.clock;
               rst_in;
               tick = character;
               read = r.crtc_read;
               write = r.crtc_write;
               a0 = r.addr.:(0);
               wdata = r.wdata;
               dack = dma.dack.:(2);
               (* the controller's write cycle, which reads the memory *)
               xfer = dma.xfer &: dma.dack.:(2) &: dma.memw;
               data = read_data;
             });
        Dma.O.Of_signal.assign dma
          (Dma.create
             {
               Dma.I.clock;
               rst_in;
               tick;
               write = r.dmac_write;
               a = r.addr.:[3, 0];
               wdata = r.wdata;
               drq = concat_msb [ gnd; crtc.drq |: i.drq; zero 2 ];
               hlda = core.pins.hlda &: ~:(i.hold);
               ready = vdd;
             });
        ppi_read <== r.ppi_read;
        ppi_write <== r.ppi_write;
        let keyboard = Keyboard.create { Keyboard.I.lines = ppi.pa; keyboard = i.keyboard } in
        Ppi.O.Of_signal.assign ppi
          (Ppi.create
             {
               Ppi.I.clock;
               rst_in;
               read = r.ppi_read;
               write = r.ppi_write;
               a = r.addr.:[1, 0];
               wdata = r.wdata;
               pa_in = ones 8;
               pb_in = keyboard.rows;
               pc_in = keyboard.sense @: ones 5;
             });
        { Bus.Data.ram = ram.rdata; rom; ppi = ppi.rdata; crtc = crtc.rdata })
  in
  di <== bus.cpu_di;
  read_data <== bus.rdata;
  let d = core.debug in
  {
    O.pins = core.pins;
    regs =
      {
        Regs.acc = d.acc;
        bc = d.bc;
        de = d.de;
        hl = d.hl;
        sp = d.sp;
        pc = d.pc;
        wz = d.wz;
        z = d.z;
        s = d.s;
        p = d.p;
        c = d.c;
        ac = d.ac;
      };
    obs_tick = tick;
    obs_cpu_di = bus.cpu_di;
    obs_ready = i.ready;
    obs_hold = hold;
    obs_int = gnd;
    obs_shadow = bus.shadow;
    obs_ppi_read = ppi_read;
    obs_ppi_write = ppi_write;
    obs_ppi_pa = ppi.pa;
    obs_ppi_pb = ppi.pb;
    obs_ppi_pc = ppi.pc;
    obs_hrq = dma.hrq;
    obs_dack = dma.dack;
    obs_tc = dma.tc;
    obs_drq = crtc.drq;
    scan = crtc.scan;
    fill = crtc.fill;
    obs_frame = crtc.frame;
    obs_underrun = crtc.underrun;
    commit = bus.commit;
    unsupported = bus.unsupported |: crtc.unsupported |: ppi.unsupported |: dma.unsupported;
  }

let create_loadable ?rom ?frame_interrupt (i : t With_loader.t) =
  create ?rom ?frame_interrupt ~loader:i.load i.sys

(** The circuit as Verilog is written from it: with [loader] for a simulation build, without for
    synthesis. *)
let circuit ?rom ~loader () =
  if loader then
    let module C = Circuit.With_interface (With_loader) (O) in
    C.create_exn ~name (create_loadable ?rom)
  else
    let module C = Circuit.With_interface (I) (O) in
    C.create_exn ~name (create ?rom)
