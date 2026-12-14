(* The 32 KiB RAM at 0000-7fff. *)

let address_bits = 15
let words = 1 lsl address_bits

(* the memory's name, by which a simulation finds its words *)
let name = "rk86_ram"

(** An image of the whole RAM: [s] from 0000, zeros after it. *)
let image s =
  if String.length s > words then invalid_arg "Ram.image: larger than the RAM";
  s ^ String.make (words - String.length s) '\000'
