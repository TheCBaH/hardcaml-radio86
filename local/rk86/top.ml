(* The Radio-86RK: the core, the bus, RAM, the monitor ROM, PPI 1 with the keyboard and the tape, the
   DMA controller, whose channel 2 serves the CRTC, and the CRTC with the video circuit, on one
   16 MHz clock, from which the CPU's T-state enable, which clocks the controller too, and the
   character clock are divided. The speaker is the core's INTE; there is no interrupt. The peripheral
   of the DMA's other direction puts ff on the bus.

   The simulation build adds the RAM loader and the inputs of {!Bench}, with which a bench stretches
   transfers, takes the bus, drives the controller. Its HOLD and master come before the
   controller's: HLDA is the controller's only while the bench's HOLD is low. The [obs_] outputs and
   the commit record are what the trace profile binds (observatory/rk86/bindings.ml). *)
(* [Hardcaml.Ram] shadows it below *)
module Memory = Ram
open Hardcaml
open Signal
module Core = I8080_rtl.Core

let name = "rk86_top"

(* 16 MHz / 9 and / 12: the CPU's T-states and the CRTC's character clock *)
let cpu_divide = 9
let crtc_divide = 12

module I = struct
  type 'a t = { clock : 'a; rst_in : 'a; keyboard : 'a Keyboard.Keys.t; tape_in : 'a }
  [@@deriving hardcaml]
end

(** What a bench of the simulation build drives beside the machine; without one they are idle. *)
module Bench = struct
  type 'a t = {
    ready : 'a;  (** the CPU's READY *)
    hold : 'a;
    drq : 'a;  (** a request of channel 2, beside the CRTC's *)
    master : 'a Bus.Master.t;
  }
  [@@deriving hardcaml]

  let idle () =
    { ready = vdd; hold = gnd; drq = gnd; master = Bus.Master.(map port_widths ~f:zero) }
end

(** The inputs of the simulation build. *)
module Simulation = struct
  type 'a t = { sys : 'a I.t; bench : 'a Bench.t; load : 'a Memory.Loader.t } [@@deriving hardcaml]
end

(** The inputs of a build that drives the keyboard and the RAM loader and nothing of the bench, whose
    inputs are idle: Verilator folds them away. *)
module Loaded = struct
  type 'a t = { sys : 'a I.t; load : 'a Memory.Loader.t } [@@deriving hardcaml]
end

(** The inputs of the loadable-ROM build: those of {!Loaded} and the loader of the monitor and the font,
    which RESET does not clear. *)
module Loaded_roms = struct
  type 'a t = { sys : 'a I.t; load : 'a Memory.Loader.t; roms : 'a Rom.Loader.t }
  [@@deriving hardcaml]
end

(** Whether the monitor and the font are constants of the circuit, or memories that [Loaded_roms] fills. *)
type roms = Constant | Loadable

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
    speaker : 'a;
    tape_out : 'a;
    video : 'a Video.O.t; [@rtlprefix "video_"]  (** dots and syncs *)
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
    unsupported : 'a; [@bits 4]  (** strobes: bus, CRTC, PPI, DMA from bit 0 *)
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
  count -- Printf.sprintf "div%d" n ==:. n - 1

(** [rom] stands for the 2 KiB monitor. [loader] and [bench] are the simulation build's; without
    [frame_interrupt] the CRTC never reports a frame. [rom_loader] makes the monitor and the font
    memories, and [rom] is not used. *)
let create ?(rom = Roms.monitor) ?loader ?rom_loader ?bench ?frame_interrupt (i : t I.t) =
  let bench = match bench with Some b -> b | None -> Bench.idle () in
  let clock = i.clock and rst_in = i.rst_in in
  let tick = enable ~clock ~rst_in cpu_divide in
  let character = enable ~clock ~rst_in crtc_divide in
  let di = wire 8 and read_data = wire 8 and ppi_read = wire 1 and ppi_write = wire 1 in
  let ppi = Ppi.O.Of_signal.wires () and dma = Dma.O.Of_signal.wires () in
  let crtc = Crtc.O.Of_signal.wires () in
  let hold = bench.hold |: dma.hrq in
  let core =
    Core.create { Core.I.clock; tick; rst_in; ready = bench.ready; hold; int_req = gnd; di }
  in
  let master =
    Bus.Master.Of_signal.mux2 bench.master.owner_dma bench.master (Dma.master dma ~data:(ones 8))
  in
  let bus =
    Bus.create { Bus.I.clock; rst_in; tick; ready = bench.ready; pins = core.pins; master }
      ~devices:(fun r ->
        let ram =
          Memory.create ?loader
            {
              Memory.I.clock;
              addr = r.addr.:[Memory.address_bits - 1, 0];
              rd = r.mem_read;
              we = r.ram_write -- "ram_we";
              wdata = r.wdata;
            }
        in
        let rom =
          let rd = r.mem_read and addr = r.addr.:[10, 0] in
          match rom_loader with
          | None -> Rom.create ~clock ~contents:rom ~rd ~addr
          | Some loader -> Rom.create_loadable ~font:false ~clock ~loader ~rd ~addr
        in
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
               drq = concat_msb [ gnd; crtc.drq |: bench.drq; zero 2 ];
               hlda = core.pins.hlda &: ~:(bench.hold);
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
               pc_in = keyboard.sense @: i.tape_in @: ones 4;
             });
        { Bus.Data.ram = ram.rdata; rom; ppi = ppi.rdata; crtc = crtc.rdata })
  in
  di <== bus.cpu_di;
  read_data <== bus.rdata;
  let video =
    Video.create ?font_loader:rom_loader
      {
        Video.I.clock;
        rst_in;
        tick = character;
        scan = crtc.scan;
        lc = crtc.lc;
        hrtc = crtc.hrtc;
        vrtc = crtc.vrtc;
      }
  in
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
    speaker = core.pins.inte;
    tape_out = ppi.pc.:(0);
    video;
    obs_tick = tick;
    obs_cpu_di = bus.cpu_di;
    obs_ready = bench.ready;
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
    unsupported = concat_lsb [ bus.unsupported; crtc.unsupported; ppi.unsupported; dma.unsupported ];
  }

let create_simulation ?rom ?frame_interrupt (i : t Simulation.t) =
  create ?rom ?frame_interrupt ~loader:i.load ~bench:i.bench i.sys

let create_loaded ?rom (i : t Loaded.t) = create ?rom ~loader:i.load i.sys
let create_loaded_roms (i : t Loaded_roms.t) = create ~loader:i.load ~rom_loader:i.roms i.sys

(** The circuit as Verilog is written from it: the simulation build, or without it the machine alone,
    for synthesis. *)
let circuit ?rom ~simulation () =
  if simulation then
    let module C = Circuit.With_interface (Simulation) (O) in
    C.create_exn ~name (create_simulation ?rom)
  else
    let module C = Circuit.With_interface (I) (O) in
    C.create_exn ~name (create ?rom)

(** The simulation build with an idle bench, as the batched Verilator engine runs it. With [Loadable]
    the monitor and the font come in through the ROM loader and [rom] is not used. *)
let circuit_loaded ?rom ?(roms = Constant) () =
  match roms with
  | Constant ->
      let module C = Circuit.With_interface (Loaded) (O) in
      C.create_exn ~name (create_loaded ?rom)
  | Loadable ->
      let module C = Circuit.With_interface (Loaded_roms) (O) in
      C.create_exn ~name create_loaded_roms
