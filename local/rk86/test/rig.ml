(* What the tests of the top share: a synthetic program in place of the monitor, stepping the
   Cyclesim bench, its commits, and its waveform read back through the trace profile. *)
module Sim = Rk86.Sim
module Observe = Rk86_observe.Observe
module Commits = Rk86_observe.Commits

let get = Sim.get
let set = Sim.set

(* a 2 KiB ROM holding [code] at its start *)
let rom code = code ^ String.make (2048 - String.length code) '\000'

(* The core starts in the ROM through the reset shadow and jumps into it:
     0000 jmp f803    f803 lxi sp,7000    f806 lda 2000    f809 sta 2001
     f80c mvi a,5a    f80e sta 2002       f811 jmp f811 *)
let program = rom "\xc3\x03\xf8\x31\x00\x70\x3a\x00\x20\x32\x01\x20\x3e\x5a\x32\x02\x20\xc3\x11\xf8"

(* a RAM image with no zero where the program looks *)
let pattern = String.init Rk86.Ram.words (fun a -> Char.chr ((a + (a lsr 8) + 1) land 0xff))
let byte s a = Char.code s.[a]

type commit = { cycle : int; write : bool; addr : int; data : int; dma : bool }

(* the commit of the cycle just run *)
let commit (t : Sim.t) =
  let c = t.o.commit in
  if get c.bus_commit = 0 then None
  else
    Some
      {
        cycle = t.cycles - 1;
        write = get c.bus_write = 1;
        addr = get c.bus_addr;
        data = get c.bus_data;
        dma = get c.bus_owner = 1;
      }

let line c =
  Printf.sprintf "@%d %s %04x %02x %s" c.cycle
    (if c.write then "w" else "r")
    c.addr c.data
    (if c.dma then "dma" else "cpu")

let ticked (t : Sim.t) = get t.o.obs_tick = 1

(* T1 of a machine cycle at [addr] *)
let starts (t : Sim.t) addr = get t.o.pins.sync = 1 && get t.o.pins.a = addr
let until = Rk86.Scenario.until
let clocks = Rk86.Scenario.clocks
let ticks = Rk86.Scenario.ticks

let committed ~write addr t =
  match commit t with Some c -> c.write = write && c.addr = addr | None -> false

(* a RESET pulse of [n] master clocks *)
let reset ?each (t : Sim.t) n =
  set t.i.rst_in 1;
  clocks ?each t n;
  set t.i.rst_in 0

(* [f] on a bench that writes its waveform, read back through the profile *)
let captured ?(rom = program) ?(ram = pattern) f =
  let file = Filename.temp_file "rk86" ".vcd" in
  Fun.protect
    ~finally:(fun () -> Sys.remove file)
    (fun () ->
      Out_channel.with_open_bin file (fun vcd -> f (Sim.create ~rom ~vcd ~ram ()));
      match Observe.run Rk86_observe.Bindings.top (Hwfrp_native.open_file file) with
      | Ok capture -> capture
      | Error l -> failwith (String.concat "\n" l))

(* [f] on a bench, whose RAM the caller can read, then again on one that writes its waveform; [f]
   only drives, so both run alike *)
let observed ?(rom = program) ?(ram = pattern) f =
  let t = Sim.create ~rom ~ram () in
  f t;
  (t, captured ~rom ~ram f)

let bus_outs (c : Observe.capture) =
  List.filter_map
    (function
      | Rk86_observe.Events.Bus o -> Some o
      | Cpu _ | Ppi _ | Dma _ | Crtc _ | Fetch _ | Reset_release _ | Unsupported _ | Action _ ->
          None)
    c.events

(* RAM as the commits of the waveform leave it *)
let replayed ?(ram = pattern) c addr =
  let m =
    List.fold_left Commits.Mem_fold.step
      (Commits.Mem_fold.create ~size:Rk86.Ram.words ~baseline:ram ())
      (bus_outs c)
  in
  match Commits.Mem_fold.byte m addr with Some v -> v | None -> failwith "Rig.replayed"

(* the events that name [addr], and the resets *)
let print_events (c : Observe.capture) addrs =
  let names a = function Some x -> List.mem x a | None -> false in
  let keep = function
    | Rk86_observe.Events.Bus (Commits.Commit x) -> names addrs x.addr
    | Bus (Discarded d) -> names addrs d.addr
    | Bus (Reset _) -> true
    | Cpu { ev = I8080_trace.Events.Bus (Done x); _ } -> names addrs x.addr
    | Cpu { ev = I8080_trace.Events.Bus (Abandoned x); _ } -> names addrs x.cycle.addr
    | Bus (Note _)
    | Cpu _ | Ppi _ | Dma _ | Crtc _ | Fetch _ | Reset_release _ | Unsupported _ | Action _ ->
        false
  in
  List.iter
    (fun e -> if keep e then Option.iter print_endline (Rk86_observe.Events.to_text e))
    c.events

(* the writes of boot-writes.expected: those of the boot and those of one turn of the key loop *)
let expected_writes () =
  let lines =
    In_channel.with_open_text "boot-writes.expected" In_channel.input_lines
    |> List.filter (fun l -> l <> "" && l.[0] <> '#')
  in
  let rec split boot = function
    | "pass" :: pass -> (List.rev boot, pass)
    | l :: rest -> split (l :: boot) rest
    | [] -> failwith "boot-writes.expected: no pass"
  in
  split [] lines
