(* Runs of the test top, some of which react to what it does. The inputs they apply are the stimulus
   the Verilator bench replays, over the same RAM image. *)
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

(** The address of the instruction fetch whose T1 ends in the cycle just run. *)
let fetch (t : Sim.t) =
  if get t.o.obs_tick = 1 && get t.o.pins.sync = 1 && get t.o.pins.dout = 0xa2 then
    Some (get t.o.pins.a)
  else None

type t = {
  name : string;
  ram : string;  (** the RAM image the run starts from *)
  drive : ?each:(Sim.t -> unit) -> Sim.t -> unit;
}

(* the monitor's entry_getc, which loops while no key is down (monitor.sym) *)
let entry_getc = 0xfe63

(** The monitor boots to its prompt and goes [passes] times round the loop that waits for a key. *)
let boot ?(passes = 4) ?each t =
  let left = ref (passes + 1) in
  until ?each t (fun t ->
      if fetch t = Some entry_getc then decr left;
      !left = 0)

let boot_to_prompt = { name = "boot-to-prompt"; ram = ""; drive = (fun ?each t -> boot ?each t) }

(** The CRTC's command and status register. *)
let status = 0xc001

let status_read_commits (t : Sim.t) =
  let c = t.o.commit in
  get c.bus_commit = 1 && get c.bus_write = 0 && get c.bus_addr = status

(** What the second master of {!status_read_ready_grant} reads at 2000, and writes to 2001. *)
let master_reads = 0xa7

let master_writes = 0x5a

(* The monitor boots. Its first status read waits on READY, with HOLD requested, until the byte on the
   bus has IR. The clock after the read commits, the second master owns the bus: it reads 2000, writes
   2001 and keeps the bus past the T-state in which the core's bus model reads the accepted byte. The
   run ends after the next status read. *)
let grant_on_status ?each (t : Sim.t) =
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
  set m.dma_dout master_writes;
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

let status_read_ready_grant =
  {
    name = "status-read-ready-grant";
    ram = String.make 0x2000 '\000' ^ String.make 1 (Char.chr master_reads);
    drive = grant_on_status;
  }

(** A stand-in for the CRTC's request on [drq], to be given every cycle: bursts of [burst] transfers,
    [gap] master clocks apart. The request falls with the DACK of a burst's last transfer. *)
let requests ?(burst = 8) ?(gap = 701) () =
  let wait = ref gap and acked = ref 0 and ack = ref false in
  fun (t : Sim.t) ->
    let was = !ack in
    ack := get t.o.obs_dack land 4 <> 0;
    if get t.i.drq = 0 then begin
      decr wait;
      if !wait <= 0 then begin
        set t.i.drq 1;
        acked := 0
      end
    end
    else if !ack && not was then begin
      incr acked;
      if !acked = burst then begin
        set t.i.drq 0;
        wait := gap
      end
    end

(* the DMA controller's mode set register, and the monitor's last byte for it *)
let mode_set = 0xe008
let monitor_mode = 0xa4

(* The monitor boots with requests from the start. From when it first sets the controller going the
   run goes on for the time of some hundred transfers. *)
let boot_with_requests ?(each = ignore) (t : Sim.t) =
  let requests = requests () in
  let each t =
    requests t;
    each t
  in
  until ~each t (fun t ->
      let c = t.o.commit in
      get c.bus_commit = 1
      && get c.bus_write = 1
      && get c.bus_addr = mode_set
      && get c.bus_data = monitor_mode);
  clocks ~each t 60_000

let dma_bursts = { name = "dma-bursts"; ram = ""; drive = boot_with_requests }
let all = [ boot_to_prompt; status_read_ready_grant; dma_bursts ]
