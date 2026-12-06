(* The Radio-86RK bus, decoded from the raw pins of {!I8080_rtl.Core}. There is no 8228: a read
   follows DBIN, a write WR, and IN or OUT to port pp reaches address pp:pp through the same decode.

   A transfer is one event, the commit record, strobed for one master clock:
   - a CPU read where the core latches its byte: the tick that ends the last T2 or TW (DBIN, READY);
   - a CPU write on its completion edge: the tick that ends T3 (WR low, WAIT low);
   - a transfer of the second master on its [dma_xfer] strobe.
   RESET has priority on that edge, as in the core: nothing commits under it. Writes and the side
   effects of device reads happen on the same strobe.

   Out of RESET the ROM also answers reads of 0000-0fff, so that the core starts in it; a flip-flop
   RESET clears ends this on the first accepted read of f000-ffff. Writes there reach the RAM.

   Memory timing: the read is synchronous. {!Request.mem_read} is high while DBIN (or the second
   master's read) is, with the address stable, and the data is registered at the end of that master
   clock. The core latches at the earliest on the tick that ends T2, so ticks at least two master
   clocks apart give it the data of its own address; the second master holds its address and read
   for a clock before [dma_xfer]. *)
open Hardcaml
open Signal
module Pins = I8080_rtl.Core.Pins

(** The second bus master, which owns the bus while [owner_dma] is high. It reads and writes memory;
    device registers have side effects only for the CPU. *)
module Master = struct
  type 'a t = {
    owner_dma : 'a;
    dma_a : 'a; [@bits 16]
    dma_dout : 'a; [@bits 8]
    dma_read : 'a;
    dma_write : 'a;
    dma_xfer : 'a;  (** one master clock: the transfer completes *)
  }
  [@@deriving hardcaml]
end

module Commit = struct
  type 'a t = {
    bus_commit : 'a;
    bus_write : 'a;
    bus_addr : 'a; [@bits 16]
    bus_data : 'a; [@bits 8]  (** the byte accepted by a read, written by a write *)
    bus_owner : 'a;  (** 0: the CPU, 1: the second master *)
  }
  [@@deriving hardcaml]
end

module I = struct
  type 'a t = {
    clock : 'a;
    rst_in : 'a;
    tick : 'a;  (** the CPU's T-state enable *)
    ready : 'a;  (** the CPU's READY input *)
    pins : 'a Pins.t;
    master : 'a Master.t;
  }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t = {
    cpu_di : 'a; [@bits 8]
        (** the CPU's data input: the addressed byte while DBIN, then the one it accepted *)
    rdata : 'a; [@bits 8]  (** the addressed byte, as the second master reads it *)
    commit : 'a Commit.t;
    shadow : 'a;  (** the ROM answers reads of 0000-0fff *)
    unsupported : 'a;  (** a strobe: an access that no model here stands for *)
  }
  [@@deriving hardcaml]
end

(** What the bus asks of memory and devices. *)
module Request = struct
  type 'a t = {
    addr : 'a;
    wdata : 'a;
    mem_read : 'a;  (** the synchronous read enable of the memories *)
    ram_write : 'a;
    ppi_read : 'a;  (** a CPU read of PPI 1 commits *)
    ppi_write : 'a;  (** a CPU write to PPI 1 commits *)
    crtc_read : 'a;  (** a CPU read of the CRTC commits *)
    crtc_write : 'a;
    dmac_write : 'a;  (** a CPU write to the DMA controller commits *)
  }
end

(** What they answer for {!Request.addr}. *)
module Data = struct
  type 'a t = { ram : 'a; rom : 'a; ppi : 'a; crtc : 'a }
end

(* 0000-7fff RAM; 8000-9fff PPI 1; a000-bfff PPI 2, absent on the base machine: writes do nothing,
   reads give ff, and only a read of its port A, the data of a ROM disk, is flagged; c000-dfff CRTC;
   e000-ffff writes go to the DMA controller; f000-ffff reads the ROM. *)
let create ~(devices : t Request.t -> t Data.t) (i : t I.t) =
  let m = i.master and p = i.pins in
  let owner = m.owner_dma in
  let cpu = ~:owner &: i.tick &: ~:(i.rst_in) in
  let cpu_read = cpu &: p.dbin &: i.ready in
  let cpu_write = cpu &: ~:(p.wr_n) &: ~:(p.wait_) in
  let dma = owner &: m.dma_xfer &: (m.dma_read |: m.dma_write) &: ~:(i.rst_in) in
  let commit = cpu_read |: cpu_write |: dma in
  let write = mux2 owner m.dma_write ~:(p.wr_n) in
  let addr = mux2 owner m.dma_a p.a in
  let wdata = mux2 owner m.dma_dout p.dout in
  let block = addr.:[15, 13] in
  let ram = ~:(addr.:(15)) in
  let ppi = block ==:. 4 and ppi2 = block ==:. 5 and crtc = block ==:. 6 in
  let dmac = block ==:. 7 in
  let rom = addr.:[15, 12] ==:. 0xf in
  let spec = Reg_spec.create ~clock:i.clock ~clear:i.rst_in () in
  let released = reg_fb spec ~width:1 ~f:(fun r -> r |: (commit &: ~:write &: rom)) in
  let shadowed = ~:released &: (addr.:[15, 12] ==:. 0) in
  let d =
    devices
      {
        Request.addr;
        wdata;
        mem_read = mux2 owner m.dma_read p.dbin;
        ram_write = commit &: write &: ram;
        ppi_read = cpu_read &: ppi;
        ppi_write = cpu_write &: ppi;
        crtc_read = cpu_read &: crtc;
        crtc_write = cpu_write &: crtc;
        dmac_write = cpu_write &: dmac;
      }
  in
  let rdata =
    mux2 (rom |: shadowed) d.rom @@ mux2 ram d.ram @@ mux2 ppi d.ppi @@ mux2 crtc d.crtc @@ ones 8
  in
  let held = reg spec ~enable:cpu_read rdata in
  {
    O.cpu_di = mux2 p.dbin rdata held;
    rdata;
    commit =
      {
        Commit.bus_commit = commit;
        bus_write = write;
        bus_addr = addr;
        bus_data = mux2 write wdata rdata;
        bus_owner = owner;
      };
    shadow = ~:released;
    unsupported = cpu_read &: ppi2 &: (addr.:[1, 0] ==:. 0);
  }
