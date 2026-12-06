(* Cyclesim harness around [Core]: 64 KiB RAM, I/O ports, a K4 stimulus, the K4 pin trace and,
   optionally, the waveform written by Vcd.wrap for hwfrp. It does what the vm80a harness does: a cycle
   whose status word at SYNC is IN, OUT or an interrupt acknowledge never touches memory (the stimulus
   supplies the bytes of INTA cycles), a boot preamble may run from 0 until the first fetch at its end
   address, and a run stops at the halt cycle or after an OUT to a stop port.

   The inputs of T-state k are chosen from the pins of T-state k, which are the outputs after the
   previous clock edge (the core is Moore, so they do not depend on the inputs): the memory answers
   the address it sees, and READY follows the schedule. *)
open Hardcaml
module Sim = Cyclesim.With_interface (System.I) (System.O)

type sample = {
  n : int;  (** T-state number, counted from the first cycle of the run *)
  a : int;
  dout : int option;  (** [None] when the core does not drive the data bus *)
  din : int option;  (** [None] when the harness does not drive it *)
  sync : bool;
  dbin : bool;
  wr_n : bool;
  wait : bool;
  hlda : bool;
  inte : bool;
  ready : bool;
  hold : bool;
  int_ : bool;
  reset : bool;
  tstate : int;
  cycle : int;
  accept : bool;
  acc : int;
  pc : int;
}

type write = { at : int; addr : int; data : int }
type stop = Halt | Port of int | Budget

type boot = {
  code : string;  (** loaded at 0 over the memory, which is restored when the run reaches [pc] *)
  pc : int;  (** the address of the first fetch that counts *)
}

type result = {
  samples : sample list;
  io_out : (int * int) list;  (** (port, byte) of each OUT, in order; empty without [history] *)
  stop : stop;
  writes : write list;  (** one entry per completed memory write; empty without [history] *)
  pending_write : write option;  (** still in Tw when the run ended: not applied *)
  pending_out : (int * int) option;  (** the same for an OUT *)
  counted : int option;  (** K2: first SYNC through the first TWH, [None] if the run never halted *)
  pre_sync : int;  (** samples before the first SYNC *)
  memory : Bytes.t;
}

let bit r = Bits.to_int !r = 1
let int r = Bits.to_int !r

let pins_of (o : Bits.t ref Core.Pins.t) =
  (int o.a, int o.dout, bit o.dout_en, bit o.sync, bit o.dbin, bit o.wr_n, bit o.wait_)

(* The pins of the cycle that has not started: reset state, nothing driven, WR inactive. *)
let idle_pins = (0, 0, false, false, false, true, false)

(* The strobes of {!Sysctl}, active high: MEMR, MEMW, IOR, IOW, INTA. *)
let strobes_of (s : Bits.t ref Sysctl.O.t) =
  (not (bit s.memr_n), not (bit s.memw_n), not (bit s.ior_n), not (bit s.iow_n), not (bit s.inta_n))

let no_strobes = (false, false, false, false, false)

let load_program memory ~origin bytes =
  if origin < 0 || origin + String.length bytes > Bytes.length memory then
    invalid_arg "Harness.load_program: image does not fit in 64 KiB";
  Bytes.blit_string bytes 0 memory origin (String.length bytes)

let new_memory ?(fill = 0) () = Bytes.make 0x10000 (Char.chr fill)

(* K5: the CP/M shim, the same 34 bytes in every runner. *)
let shim_handler =
  "\x79\xfe\x02\xca\x0e\xfe\xfe\x09\xca\x12\xfe\xd3\xfe\xc9\x7b\xd3\x01\xc9\x1a\xfe\x24\xc8\xd3\x01\x13\xc3\x12\xfe"

let load_shim memory =
  load_program memory ~origin:0 "\xd3\xff\x76";
  load_program memory ~origin:5 "\xc3\x00\xfe";
  load_program memory ~origin:0xfe00 shim_handler

(* The preamble of the release's .COM runs: SP, BC, DE, HL and A set, then a jump to the program. *)
let com_boot =
  {
    code = "\x31\x00\xfe\x01\x00\x00\x11\x00\x00\x21\x00\x00\x3e\x01\xb7\x3e\x00\xc3\x00\x01";
    pc = 0x100;
  }

(* [tick_every] > 1 runs the implementation clock faster than the T-state: the CPU advances only in the
   cycle where [tick] is high, the inputs are held in the others. [halt_samples] is how many halted (or
   stopped) samples to record after the first; with [halt_stop] false the halt cycle does not end the
   run (an interrupt may). [on_sample] sees every T-state as it ends; with [record] false the samples
   are not kept (the result's list is empty). [on_write] and [on_out] see each memory write and OUT as
   it completes; with [history] false the result does not list them, and with [record] false too a run
   of any length needs constant memory. [probe] sees every clock cycle: the inputs
   applied and the outputs before the edge. With [strobes] the memory and the ports answer the strobes
   of {!Sysctl} instead of the status word, and a strobe that disagrees with DBIN or WR is an error. *)
let run ?(tick_every = 1) ?(halt_samples = 2) ?(halt_stop = true) ?(max_tstates = 100_000)
    ?(record = true) ?(history = true) ?on_write ?on_out ?on_sample ?vcd ?probe
    ?(stim = Stimulus.empty) ?(in_default = 0xff) ?(stop_ports = []) ?boot ?(strobes = false)
    ~memory () =
  if tick_every < 1 then invalid_arg "Harness.run: tick_every";
  if
    List.exists
      (fun (s : Stimulus.statement) -> match s.signal with Key _ -> true | _ -> false)
      stim.events
  then invalid_arg "Harness.run: the system has no keyboard";
  let sim = Sim.create System.create in
  let sim = match vcd with Some oc -> Vcd.wrap oc sim | None -> sim in
  let i = Cyclesim.inputs sim and out = Cyclesim.outputs ~clock_edge:Before sim in
  let after = Cyclesim.outputs ~clock_edge:After sim in
  let o = out.core.pins and d = out.core.debug in
  Cyclesim.reset sim;
  let set r b = r := if b then Bits.vdd else Bits.gnd in
  let saved_boot =
    Option.map
      (fun b ->
        let saved = Bytes.sub memory 0 (String.length b.code) in
        Bytes.blit_string b.code 0 memory 0 (String.length b.code);
        (b, saved))
      boot
  in
  let booting = ref (saved_boot <> None) in
  let samples = ref [] and writes = ref [] and io_out = ref [] in
  let pending = ref None in
  let schedule = Stimulus.start stim in
  let cycles = ref (-1) in
  let first_sync = ref None and halted_at = ref None in
  (* an OUT to a stop port: the port, then the first sample after its WR pulse *)
  let stop_port = ref None and stop_at = ref None in
  let stop = ref false in
  let pins = ref idle_pins and strobe_pins = ref no_strobes in
  let din = ref 0 and prev_dbin = ref false in
  let kind = ref `Mem_read in
  let in_bytes = Hashtbl.create 4 in
  List.iter
    (fun (p, b) ->
      Hashtbl.replace in_bytes p (Option.value (Hashtbl.find_opt in_bytes p) ~default:[] @ b))
    stim.io;
  let inta = ref stim.inta in
  let next r =
    match !r with
    | [] -> None
    | x :: l ->
        r := l;
        Some x
  in
  let n = ref 0 in
  let commit (at, addr, data, kind) =
    match kind with
    | `Out ->
        let o = (addr land 0xff, data) in
        if history then io_out := o :: !io_out;
        Option.iter (fun f -> f o) on_out;
        if List.mem (addr land 0xff) stop_ports && !stop_port = None then
          stop_port := Some (addr land 0xff)
    | _ ->
        Bytes.set memory addr (Char.chr data);
        let w = { at; addr; data } in
        if history then writes := w :: !writes;
        Option.iter (fun f -> f w) on_write
  in
  while (not !stop) && !n < max_tstates do
    let k = !n in
    let a, dout, dout_en, sync, dbin, wr_n, wait = !pins in
    if sync then begin
      incr cycles;
      (if not strobes then
         kind :=
           match dout with
           | 0x42 -> `In
           | 0x10 -> `Out
           | s when s land 1 = 1 -> `Inta
           | s -> if s land 2 = 0 then `Mem_write else `Mem_read);
      (match !booting with
      | true when dout = 0xa2 && match saved_boot with Some (b, _) -> a = b.pc | None -> false ->
          let _, saved = Option.get saved_boot in
          Bytes.blit saved 0 memory 0 (Bytes.length saved);
          booting := false;
          Stimulus.new_epoch schedule;
          cycles := 0;
          first_sync := Some k
      | _ -> ());
      Stimulus.open_cycle schedule ~cycle:!cycles ~n:k;
      if !first_sync = None && not !booting then first_sync := Some k
    end;
    if strobes then begin
      let memr, memw, ior, iow, inta_ = !strobe_pins in
      let one l =
        match List.filter_map (fun (b, x) -> if b then Some x else None) l with
        | [] -> None
        | [ x ] -> Some x
        | _ -> failwith (Printf.sprintf "Harness: two strobes in T-state %d" k)
      in
      let disagree what =
        failwith (Printf.sprintf "Harness: %s and the strobes disagree in T-state %d" what k)
      in
      (match (one [ (memr, `Mem_read); (ior, `In); (inta_, `Inta) ], dbin) with
      | Some r, true -> kind := r
      | None, false -> ()
      | _ -> disagree "DBIN");
      match (one [ (memw, `Mem_write); (iow, `Out) ], wr_n) with
      | Some w, false -> kind := w
      | None, true -> ()
      | _ -> disagree "WR"
    end;
    let sig_ s = Stimulus.value schedule ~n:k s in
    let ready = sig_ Ready and hold = sig_ Hold and int_ = sig_ Int and reset = sig_ Reset in
    if reset then begin
      cycles := -1;
      Stimulus.new_epoch schedule
    end;
    (* the memory (or the port) answers while DBIN is high; the byte stays for the sample that ends the read *)
    let drives = dbin || !prev_dbin in
    if dbin then
      begin match !kind with
      | `In ->
          if not !prev_dbin then begin
            let port = a land 0xff in
            let left = ref (Option.value (Hashtbl.find_opt in_bytes port) ~default:[]) in
            din := Option.value (next left) ~default:in_default;
            Hashtbl.replace in_bytes port !left
          end
      | `Inta -> if not !prev_dbin then din := Option.value (next inta) ~default:in_default
      | _ -> din := Char.code (Bytes.get memory a)
      end;
    if not (wr_n || dout_en) then failwith "Harness: WR low while the data bus is not driven";
    set i.ready ready;
    set i.hold hold;
    set i.int_req int_;
    set i.rst_in reset;
    i.di := Bits.of_int ~width:8 !din;
    (* the pins and the state of a T-state are read in its first clock cycle: RESET clears the registers
       without waiting for [tick], so the later cycles of a slower T-state may already show the cleared
       state. The pins must be the ones assumed above. *)
    let first = ref None in
    for j = 1 to tick_every do
      set i.tick (j = tick_every);
      Cyclesim.cycle sim;
      Option.iter (fun f -> f i out) probe;
      if j = 1 then begin
        if pins_of o <> !pins && k > 0 then
          failwith (Printf.sprintf "Harness: the pins of T-state %d depend on the inputs" k);
        first :=
          Some
            {
              n = k;
              a;
              dout = (if dout_en then Some dout else None);
              din = (if drives then Some !din else None);
              sync;
              dbin;
              wr_n;
              wait;
              hlda = bit o.hlda;
              inte = bit o.inte;
              ready;
              hold;
              int_;
              reset;
              tstate = int d.tstate;
              cycle = int d.cycle;
              accept = bit d.accept;
              acc = int d.acc;
              pc = int d.pc;
            }
      end
    done;
    (* A write completes on the edge that ends its T3 (WR low, WAIT low). RESET has priority on that
       edge, as in the core, whose synchronous clear abandons the cycle: nothing is written. *)
    pending := None;
    if not (wr_n || reset) then begin
      let w = (k, a, dout, !kind) in
      if wait then pending := Some w else commit w
    end;
    let s = Option.get !first in
    if record then samples := s :: !samples;
    Option.iter (fun f -> f s) on_sample;
    if halt_stop && s.tstate = Core.twh && !halted_at = None then halted_at := Some k;
    if !stop_port <> None && !stop_at = None && wr_n then stop_at := Some k;
    prev_dbin := dbin;
    pins := pins_of after.core.pins;
    strobe_pins := strobes_of after.sys;
    incr n;
    (* like the vm80a harness: two samples after the halt cycle's first, one after the stop sample *)
    let ends =
      match (!halted_at, !stop_at) with
      | Some h, _ -> Some (h + halt_samples)
      | _, Some k' -> Some (k' + halt_samples - 1)
      | _ -> None
    in
    match ends with Some e when k >= e -> stop := true | _ -> ()
  done;
  let pending_write, pending_out =
    match !pending with
    | Some (_, addr, data, `Out) -> (None, Some (addr land 0xff, data))
    | Some (at, addr, data, _) -> (Some { at; addr; data }, None)
    | None -> (None, None)
  in
  let samples = List.rev !samples in
  let pre_sync = Option.value !first_sync ~default:!n in
  let stop_reason =
    match (!halted_at, !stop_port, !stop_at) with
    | Some _, _, _ -> Halt
    | _, Some p, Some _ -> Port p
    | _ -> Budget
  in
  let counted =
    match (!halted_at, !stop_at) with
    | Some h, _ -> Some (h - pre_sync + 1)
    | _, Some s -> Some (s - pre_sync)
    | _ -> None
  in
  {
    samples;
    io_out = List.rev !io_out;
    stop = stop_reason;
    writes = List.rev !writes;
    pending_write;
    pending_out;
    counted;
    pre_sync;
    memory;
  }

(* The K4 pin trace (i8080-pin-trace v1): n = 0 is the first SYNC sample. *)
let pin_trace ?(source = "hardcaml-cyclesim") (r : result) =
  let b = Buffer.create 1024 in
  let h w = function None -> String.make w 'z' | Some v -> Printf.sprintf "%0*x" w v in
  let bit x = if x then '1' else '0' in
  Buffer.add_string b "# i8080-pin-trace v1\n";
  Buffer.add_string b
    (Printf.sprintf "# source=%s profile=i8080a/1 pre_sync=%d\n" source r.pre_sync);
  Buffer.add_string b "# n a do di sync dbin wr_n wait hlda inte ready hold int reset\n";
  List.iter
    (fun s ->
      if s.n >= r.pre_sync then
        Buffer.add_string b
          (Printf.sprintf "%d %04x %s %s %c %c %c %c %c %c %c %c %c %c\n" (s.n - r.pre_sync) s.a
             (h 2 s.dout) (h 2 s.din) (bit s.sync) (bit s.dbin) (bit s.wr_n) (bit s.wait)
             (bit s.hlda) (bit s.inte) (bit s.ready) (bit s.hold) (bit s.int_) (bit s.reset)))
    r.samples;
  Buffer.contents b
