(* Runs of the machine, some of which react to what it does. The inputs they apply are the stimulus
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

(** The monitor boots and the screen settles: past its first wait for a key nothing writes the
    screen, so the first field whose row 0 is fetched after it, and the one that follows, show the
    prompt. The run ends just after the second of them. *)
let settle ?each (t : Sim.t) =
  boot ~passes:0 ?each t;
  (* the fill moves to another field as the fetch of its row 0 starts *)
  let filling = get t.o.fill.field in
  until ?each t (fun t -> get t.o.fill.field <> filling);
  let last = get t.o.fill.field + 1 in
  until ?each t (fun t -> get t.o.obs_frame = 1 && get t.o.scan.field = last);
  ticks ?each t 4

let boot_frames = { name = "boot-frames"; ram = ""; drive = settle }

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
  let m = t.bench.master in
  until ?each t (fun t -> get t.o.pins.dbin = 1 && get t.o.pins.a = status);
  set t.bench.ready 0;
  set t.bench.hold 1;
  until ?each t (fun t -> get t.o.obs_cpu_di land (1 lsl Crtc.ir_bit) <> 0);
  set t.bench.ready 1;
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
  set t.bench.hold 0;
  until ?each t status_read_commits;
  ticks ?each t 4

let status_read_ready_grant =
  {
    name = "status-read-ready-grant";
    ram = String.make 0x2000 '\000' ^ String.make 1 (Char.chr master_reads);
    drive = grant_on_status;
  }

(** A RAM image without a zero byte. *)
let nonzero_image = String.init Ram.words (fun a -> Char.chr (1 + ((a + (a lsr 8)) mod 255)))

(* the second master takes the bus under HOLD, reads [addrs] and gives it back *)
let read_by_master ?each (t : Sim.t) addrs =
  let m = t.bench.master in
  set t.bench.hold 1;
  until ?each t (fun t -> get t.o.pins.hlda = 1);
  set m.owner_dma 1;
  set m.dma_read 1;
  List.iter
    (fun a ->
      set m.dma_a a;
      clocks ?each t 2;
      set m.dma_xfer 1;
      clocks ?each t 1;
      set m.dma_xfer 0)
    addrs;
  set m.dma_read 0;
  set m.owner_dma 0;
  set t.bench.hold 0

(* above the reach of the reset shadow *)
let preloaded = [ 0x1000; 0x2345; 0x4000; 0x7600; 0x76d0; 0x7fff ]

(* The second master reads the loaded image before the CPU has written any of it. The monitor then
   runs to its first status read, RESET falls on it, and the master reads the same addresses and
   those the CPU wrote. *)
let read_across_reset ?(each = ignore) (t : Sim.t) =
  read_by_master ~each t preloaded;
  let written = ref [] in
  until t status_read_commits ~each:(fun t ->
      let c = t.o.commit in
      if get c.bus_commit = 1 && get c.bus_write = 1 && get c.bus_addr < Ram.words then
        written := get c.bus_addr :: !written;
      each t);
  set t.i.rst_in 1;
  clocks ~each t 3;
  set t.i.rst_in 0;
  read_by_master ~each t (preloaded @ List.sort_uniq compare !written);
  until ~each t status_read_commits;
  ticks ~each t 4

let preload_survives_reset =
  { name = "preload-survives-reset"; ram = nonzero_image; drive = read_across_reset }

(* the monitor's prompt_loop, its warm start (monitor.sym) *)
let prompt_loop = 0xf86c

(* until the CPU has run [n] clocks since RESET *)
let to_clock ?each (t : Sim.t) n =
  if t.tstates < n then
    until ?each ~budget:(((n - t.tstates) * 2 * Top.cpu_divide) + 1000) t (fun t -> t.tstates >= n)

let fetched ?each ?budget t addr = until ?each ?budget t (fun t -> fetch t = Some addr)

let checkpoint ?each t : Case.checkpoint -> unit = function
  | Prompt ->
      fetched ?each t prompt_loop;
      fetched ?each t entry_getc
  | Fetch addr -> fetched ?each t addr

(* The case's keys, its checkpoint, then on to the end of the selected field: the first whose row 0
   is fetched after both the checkpoint and the release of the last key. *)
let drive_case (c : Case.t) ?each (t : Sim.t) =
  (match c.keys with
  | [] -> checkpoint ?each t c.checkpoint
  | _ ->
      boot ~passes:0 ?each t;
      let presses = Case.presses c ~after:t.tstates in
      (match Keyboard.Script.parse (Case.script presses) with
      | Ok s -> Sim.play t s
      | Error e -> failwith e);
      let last = List.nth presses (List.length presses - 1) in
      to_clock ?each t last.down;
      checkpoint ?each t c.checkpoint;
      to_clock ?each t last.up);
  let filling = get t.o.fill.field in
  until ?each t (fun t -> get t.o.fill.field <> filling);
  let selected = get t.o.fill.field in
  until ?each t (fun t -> get t.o.obs_frame = 1 && get t.o.scan.field = selected);
  ticks ?each t 4

(** The run of a case, which ends just after the field that shows its screen. *)
let of_case ~name c = { name; ram = Case.image c; drive = drive_case c }

let all = [ boot_frames; status_read_ready_grant; preload_survives_reset ]
