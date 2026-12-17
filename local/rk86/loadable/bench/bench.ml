(* The Cyclesim bench of the machine with an idle bench in either of its ROM builds, driven alike: the
   RAM image goes in through the RAM loader under RESET, the loadable build's monitor and font through
   the ROM loader. *)
open Hardcaml
module Top = Rk86.Top
module Constant = Cyclesim.With_interface (Top.Loaded) (Top.O)
module Loadable = Cyclesim.With_interface (Top.Loaded_roms) (Top.O)

type roms = { en : Bits.t ref; sel : Bits.t ref; addr : Bits.t ref; data : Bits.t ref }

type t = {
  step : unit -> unit;
  sys : Bits.t ref Top.I.t;
  load : Bits.t ref Top.Memory.Loader.t;
  roms : roms option;
  o : Bits.t ref Top.O.t;  (** as the cycle just run showed them, before its edge *)
  memory : string -> Cyclesim.Memory.t option;
  mutable cycles : int;  (** the cycles run since {!start} *)
}

let get r = Bits.to_int !r
let set r v = r := Bits.of_int ~width:(Bits.width !r) v

let config =
  let named = [ Rk86.Ram.name; Rk86.Rom.monitor_name; Rk86.Rom.font_name ] in
  {
    Cyclesim.Config.default with
    is_internal_port = Some (fun s -> List.exists (fun n -> List.mem n named) (Signal.names s));
  }

let create ~loadable () =
  let t step sys load roms o memory = { step; sys; load; roms; o; memory; cycles = 0 } in
  if loadable then begin
    let sim = Loadable.create ~config Top.create_loaded_roms in
    let i = Cyclesim.inputs sim in
    let r = i.roms in
    t
      (fun () -> Cyclesim.cycle sim)
      i.sys i.load
      (Some { en = r.rom_en; sel = r.rom_sel; addr = r.rom_addr; data = r.rom_data })
      (Cyclesim.outputs ~clock_edge:Before sim)
      (Cyclesim.lookup_mem_by_name sim)
  end
  else begin
    let sim = Constant.create ~config (fun i -> Top.create_loaded i) in
    let i = Cyclesim.inputs sim in
    t
      (fun () -> Cyclesim.cycle sim)
      i.sys i.load None
      (Cyclesim.outputs ~clock_edge:Before sim)
      (Cyclesim.lookup_mem_by_name sim)
  end

let cycle t =
  t.step ();
  t.cycles <- t.cycles + 1

let clocks t n =
  for _ = 1 to n do
    cycle t
  done

let memory t name = Option.get (t.memory name)
let byte t name address = Cyclesim.Memory.to_int (memory t name) ~address

(* [bytes] from address 0 through a loader's inputs, unrecorded *)
let feed t ~(en : Bits.t ref) ~addr ~data bytes =
  set en 1;
  String.iteri
    (fun a c ->
      set addr a;
      set data (Char.code c);
      t.step ())
    bytes;
  set en 0

(** The RAM image through the RAM loader, under RESET. *)
let write_ram t image =
  set t.sys.rst_in 1;
  set t.sys.tape_in 1;
  feed t ~en:t.load.load_en ~addr:t.load.load_addr ~data:t.load.load_data image;
  set t.load.load_addr 0;
  set t.load.load_data 0

(** The monitor and the font through the ROM loader. *)
let write_roms t ~monitor ~font =
  let r = Option.get t.roms in
  set t.sys.rst_in 1;
  set t.sys.tape_in 1;
  set r.sel 0;
  feed t ~en:r.en ~addr:r.addr ~data:r.data monitor;
  set r.sel 1;
  feed t ~en:r.en ~addr:r.addr ~data:r.data font;
  set r.sel 0;
  set r.addr 0;
  set r.data 0

let reset_clocks = Rk86_spec.Reset.clocks

(** A bench as {!Rk86.Sim.create} has it, RESET released after its clocks; the loadable build has the
    [monitor] and the [font] written first. *)
let start ?(ram = "") ?roms t =
  Option.iter (fun (monitor, font) -> write_roms t ~monitor ~font) roms;
  write_ram t (Rk86_spec.Ram.image ram);
  clocks t reset_clocks;
  set t.sys.rst_in 0
