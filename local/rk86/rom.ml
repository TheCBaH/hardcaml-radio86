(* A synchronous ROM, timed as the RAM is: the byte at [addr] is registered at the end of a clock with
   [rd]. The contents are constants of the circuit, so its Verilog holds them. *)
open Hardcaml
open Signal

let create ~clock ~contents ~rd ~addr =
  if String.length contents <> 1 lsl width addr then invalid_arg "Rom.create: size of the contents";
  let byte k = of_int ~width:8 (Char.code contents.[k]) in
  reg (Reg_spec.create ~clock ()) ~enable:rd (mux addr (List.init (String.length contents) byte))

(** The loader of the ROMs of the loadable build: a byte at [rom_addr] of the monitor ([rom_sel] low) or
    of the font (high; an address of 1 KiB or more is ignored) while [rom_en] is high. It is not the
    RAM's loader and is reached by nothing else. *)
module Loader = struct
  type 'a t = { rom_en : 'a; rom_sel : 'a; rom_addr : 'a; [@bits 11] rom_data : 'a [@bits 8] }
  [@@deriving hardcaml]
end

let monitor_name = "rk86_monitor"
let font_name = "rk86_font"

(** A ROM of [size] bytes in the shape of block RAM, read as {!create} does and written through [loader]
    only: RESET does not clear it. [font] says which of the loader's two it is. *)
let create_loadable ~font ~clock ~(loader : _ Loader.t) ~rd ~addr =
  let size = if font then 1024 else 2048 in
  let bits = num_bits_to_represent (size - 1) in
  if width addr <> bits then invalid_arg "Rom.create_loadable: address width";
  let selected = if font then loader.rom_sel &: ~:(loader.rom_addr.:(10)) else ~:(loader.rom_sel) in
  ram_rbw
    ~name:(if font then font_name else monitor_name)
    size
    ~write_port:
      {
        Write_port.write_clock = clock;
        write_address = loader.rom_addr.:[bits - 1, 0];
        write_enable = loader.rom_en &: selected;
        write_data = loader.rom_data;
      }
    ~read_port:{ Read_port.read_clock = clock; read_address = addr; read_enable = rd }
