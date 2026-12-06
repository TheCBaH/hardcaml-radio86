(* The Cyclesim bench of {!Top}, in its simulation build. The RAM image goes in through the loader
   under RESET, unrecorded; the recorded run then starts under RESET, which falls after
   {!reset_clocks} master clocks. A run can write the waveform and the inputs it applied, which the
   Verilator bench replays. *)
(* [Hardcaml.Ram] shadows it below *)
module Memory = Ram
open Hardcaml
module S = Cyclesim.With_interface (Top.Simulation) (Top.O)

let reset_clocks = 4

type t = {
  sim : (Bits.t ref Top.Simulation.t, Bits.t ref Top.O.t) Cyclesim.t;
  i : Bits.t ref Top.I.t;
  bench : Bits.t ref Top.Bench.t;
  o : Bits.t ref Top.O.t;  (** as the cycle just run showed them, before its edge *)
  ram : Cyclesim.Memory.t option;
  stimulus : (string -> unit) option;
  applied : (string, Bits.t) Hashtbl.t;
  mutable cycles : int;  (** master clocks recorded *)
  mutable tstates : int;  (** CPU clocks run out of RESET *)
  mutable keys : Keyboard.Script.run option;
  on_cycle : t -> unit;
}

let get r = Bits.to_int !r
let set r v = r := Bits.of_int ~width:(Bits.width !r) v

(** An image of the whole RAM: [s] from 0000, zeros after it. *)
let image s =
  if String.length s > Memory.words then invalid_arg "Sim.image: larger than the RAM";
  s ^ String.make (Memory.words - String.length s) '\000'

(* of any width: Bits.to_int keeps the bits of an int *)
let rec hex b =
  let w = Bits.width b in
  if w <= 32 then Printf.sprintf "%x" (Bits.to_int b)
  else hex Bits.(b.:[w - 1, 32]) ^ Printf.sprintf "%08x" (Bits.to_int Bits.(b.:[31, 0]))

(* a line "<cycle> <port> <hex>" for each input that changed *)
let record t emit =
  List.iter2
    (fun (port, _) r ->
      let v = !r in
      let same = Option.fold (Hashtbl.find_opt t.applied port) ~none:false ~some:(Bits.equal v) in
      if port <> "clock" && not same then begin
        Hashtbl.replace t.applied port v;
        emit (Printf.sprintf "%d %s %s" t.cycles port (hex v))
      end)
    Top.(I.(to_list port_names_and_widths) @ Bench.(to_list port_names_and_widths))
    (Top.I.to_list t.i @ Top.Bench.to_list t.bench)

(* the keyboard's inputs as the script holds them in the coming CPU clock *)
let press t =
  Option.iter
    (fun keys ->
      let held = Keyboard.Script.held keys ~n:t.tstates in
      t.i.keyboard.keys := held.keys;
      t.i.keyboard.modifiers := held.modifiers)
    t.keys

(** The keyboard follows [script] from now on. *)
let play t script =
  t.keys <- Some (Keyboard.Script.start script);
  press t

(** One master clock under the inputs as set. *)
let cycle t =
  Option.iter (record t) t.stimulus;
  Cyclesim.cycle t.sim;
  t.cycles <- t.cycles + 1;
  if get t.o.obs_tick = 1 && get t.i.rst_in = 0 then begin
    t.tstates <- t.tstates + 1;
    press t
  end;
  t.on_cycle t

(** The RAM image [ram] goes into [sim], whose inputs are left as the bench starts them: RESET and
    the loader's enable off, READY and the tape input high. Unrecorded, under RESET. A new simulator
    needs no [reset], which hardcaml_verilator's cannot do under Verilator 5. *)
let load ?(reset = true) (sim : (Bits.t ref Top.Simulation.t, _) Cyclesim.t) ram =
  if reset then Cyclesim.reset sim;
  let l = Cyclesim.inputs sim in
  set l.sys.rst_in 1;
  set l.sys.tape_in 1;
  set l.bench.ready 1;
  set l.load.load_en 1;
  String.iteri
    (fun a c ->
      set l.load.load_addr a;
      set l.load.load_data (Char.code c);
      Cyclesim.cycle sim)
    (image ram);
  set l.load.load_en 0;
  set l.load.load_addr 0;
  set l.load.load_data 0

(** The bench after the load, RESET released, READY and the tape input high. [stimulus] gets the
    lines of the inputs as they are applied; {!finish} writes the last. {!ram_byte} reads the RAM of
    a bench without [vcd] (Hardcaml's waveform writer cannot take a traced memory) and with
    [ram_read]: without it the RAM is not looked up, for a backend that cannot. [on_cycle] sees
    every cycle recorded, from the first under RESET. *)
let create ?rom ?frame_interrupt ?vcd ?stimulus ?(ram = "") ?(ram_read = true) ?(on_cycle = ignore)
    () =
  let traced s = ram_read && vcd = None && List.mem Memory.name (Signal.names s) in
  let config = { Cyclesim.Config.default with is_internal_port = Some traced } in
  let sim = S.create ~config (Top.create_simulation ?rom ?frame_interrupt) in
  let words = if ram_read then Cyclesim.lookup_mem_by_name sim Memory.name else None in
  load sim ram;
  let l = Cyclesim.inputs sim in
  let sim = match vcd with Some oc -> Vcd.wrap oc sim | None -> sim in
  let t =
    {
      sim;
      i = l.sys;
      bench = l.bench;
      o = Cyclesim.outputs ~clock_edge:Before sim;
      ram = words;
      stimulus;
      applied = Hashtbl.create 16;
      cycles = 0;
      tstates = 0;
      keys = None;
      on_cycle;
    }
  in
  for _ = 1 to reset_clocks do
    cycle t
  done;
  set t.i.rst_in 0;
  t

let finish t = Option.iter (fun emit -> emit (Printf.sprintf "%d end 0" t.cycles)) t.stimulus

let ram_byte t a =
  match t.ram with
  | Some words -> Cyclesim.Memory.to_int words ~address:a
  | None ->
      invalid_arg
        "Sim.ram_byte: this bench has no RAM read (it writes a waveform or has ~ram_read:false)"
