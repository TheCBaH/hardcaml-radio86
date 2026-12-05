(* The 32 KiB RAM at 0000-7fff in the shape of block RAM: one synchronous read port, registered at the
   end of a clock with [rd], and one write port. It has no initialiser and RESET does not clear it, so
   a simulation build loads an image through a loader, which takes the write port while [load_en] is
   high. A bench loads under RESET: the CPU never runs during a load. *)
open Hardcaml
open Signal

let address_bits = 15
let words = 1 lsl address_bits

module Loader = struct
  type 'a t = { load_en : 'a; load_addr : 'a; [@bits 15] load_data : 'a [@bits 8] }
  [@@deriving hardcaml]
end

module I = struct
  type 'a t = { clock : 'a; addr : 'a; [@bits 15] rd : 'a; we : 'a; wdata : 'a [@bits 8] }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t = { rdata : 'a [@bits 8] } [@@deriving hardcaml]
end

(* the memory's name, by which a simulation finds its words *)
let name = "rk86_ram"

(** Without [loader] it is tied off: the build for synthesis. *)
let create ?loader (i : t I.t) =
  let write_enable, write_address, write_data =
    match loader with
    | None -> (i.we, i.addr, i.wdata)
    | Some (l : t Loader.t) ->
        (l.load_en |: i.we, mux2 l.load_en l.load_addr i.addr, mux2 l.load_en l.load_data i.wdata)
  in
  let rdata =
    ram_rbw ~name words
      ~write_port:{ Write_port.write_clock = i.clock; write_address; write_enable; write_data }
      ~read_port:{ Read_port.read_clock = i.clock; read_address = i.addr; read_enable = i.rd }
  in
  { O.rdata }
