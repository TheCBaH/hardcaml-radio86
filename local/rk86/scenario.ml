(* Runs of the test top that react to what it does. The inputs they apply are the stimulus the
   Verilator bench replays. *)
let get = Sim.get
let set = Sim.set

(* runs until [stop] holds after a cycle; [each] sees every cycle *)
let until ?(budget = 3_000_000) ?(each = ignore) (t : Sim.t) stop =
  let rec go n =
    if n = 0 then failwith "Rk86.Scenario.until: budget";
    Sim.cycle t;
    each t;
    if not (stop t) then go (n - 1)
  in
  go budget

let clocks ?each t n =
  let left = ref n in
  until ?each t (fun _ ->
      decr left;
      !left = 0)

let ticks ?each t n =
  let left = ref n in
  until ?each t (fun t ->
      if get t.o.obs_tick = 1 then decr left;
      !left = 0)

(** The CRTC's command and status register. *)
let status = 0xc001

let status_read_commits (t : Sim.t) =
  let c = t.o.commit in
  get c.bus_commit = 1 && get c.bus_write = 0 && get c.bus_addr = status

(** The monitor boots. Its first status read waits on READY, with HOLD requested, until the byte on
    the bus has IR. The clock after the read commits, the second master owns the bus: it reads 2000
    and writes {!master_byte} to 2001, and keeps the bus past the T-state in which the core's bus
    model reads the accepted byte. The run ends after the next status read. *)
let master_byte = 0x5a

let status_read_ready_grant ?each (t : Sim.t) =
  let m = t.i.master in
  until ?each t (fun t -> get t.o.pins.dbin = 1 && get t.o.pins.a = status);
  set t.i.ready 0;
  set t.i.hold 1;
  until ?each t (fun t -> get t.o.obs_cpu_di land (1 lsl Crtc_min.ir_bit) <> 0);
  set t.i.ready 1;
  until ?each t status_read_commits;
  set m.owner_dma 1;
  set m.dma_a 0x2000;
  set m.dma_dout 0xff;
  set m.dma_read 1;
  clocks ?each t 2;
  set m.dma_xfer 1;
  clocks ?each t 1;
  set m.dma_xfer 0;
  set m.dma_read 0;
  set m.dma_write 1;
  set m.dma_a 0x2001;
  set m.dma_dout master_byte;
  clocks ?each t 1;
  set m.dma_xfer 1;
  clocks ?each t 1;
  set m.dma_xfer 0;
  ticks ?each t 3;
  set m.dma_write 0;
  set m.owner_dma 0;
  set t.i.hold 0;
  until ?each t status_read_commits;
  ticks ?each t 4
