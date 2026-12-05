(* The test top of the first Radio-86RK steps: the core, the bus, RAM, ROM, PPI 1 with the keyboard
   (the tape input is high) and a minimal CRTC, with the CPU's T-state enable and the character clock
   divided from one 16 MHz clock. READY, HOLD, the bus's second master and the keys held down are its
   inputs, so a bench can stretch transfers, take the bus and type. The [obs_] outputs and the commit
   record are what the trace profile binds (observatory/rk86/bindings.ml). *)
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
    obs_hold : 'a;
    obs_int : 'a;
    obs_shadow : 'a;
    obs_ppi_read : 'a;
    obs_ppi_write : 'a;
    obs_ppi_pa : 'a; [@bits 8]  (** the pins of PPI 1 *)
    obs_ppi_pb : 'a; [@bits 8]
    obs_ppi_pc : 'a; [@bits 8]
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
  let di = wire 8 and flagged = wire 1 and ppi_read = wire 1 and ppi_write = wire 1 in
  let ppi = Ppi.O.Of_signal.wires () in
  let core =
    Core.create { Core.I.clock; tick; rst_in; ready = i.ready; hold = i.hold; int_req = gnd; di }
  in
  let bus =
    Bus.create { Bus.I.clock; rst_in; tick; ready = i.ready; pins = core.pins; master = i.master }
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
        let crtc =
          Crtc_min.create ?frame_interrupt
            {
              Crtc_min.I.clock;
              rst_in;
              tick = character;
              read = r.crtc_read;
              write = r.crtc_write;
              a0 = r.addr.:(0);
              wdata = r.wdata;
            }
        in
        flagged <== crtc.unsupported;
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
    obs_hold = i.hold;
    obs_int = gnd;
    obs_shadow = bus.shadow;
    obs_ppi_read = ppi_read;
    obs_ppi_write = ppi_write;
    obs_ppi_pa = ppi.pa;
    obs_ppi_pb = ppi.pb;
    obs_ppi_pc = ppi.pc;
    commit = bus.commit;
    unsupported = bus.unsupported |: flagged |: ppi.unsupported;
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
