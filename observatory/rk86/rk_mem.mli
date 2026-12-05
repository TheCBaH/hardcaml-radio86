(** The Radio-86RK's memory for Rivet's i8080 model, mapped as [local/rk86/bus.ml] maps it and written
    apart from it: 0000-7fff RAM; 8000-dfff devices; e000-ffff writes go to the DMA; f000-ffff reads
    the ROM, 2 KiB twice; a read of e000-efff gives ff. Out of reset the ROM also answers reads of
    0000-0fff, until the first read of f000-ffff; writes there reach the RAM.

    The ROM and the RAM are the model's own. What a device answers is not modelled: its reads give the
    bytes observed, by address in the order they were offered. *)

type region =
  | Shadow  (** a read of 0000-0fff that the ROM answers *)
  | Rom  (** a read of f000-ffff *)
  | Ram
  | Device  (** a read of 8000-dfff, or a write of 8000-ffff *)
  | Open  (** a read of e000-efff *)

type transfer = { region : region; write : bool; addr : int; data : int }
type t

include Rivet_compute.MEMORY with type value = int and type t := t

val ram_size : int
(** 32 KiB from 0000. *)

val create : rom:string -> ?ram:string -> unit -> t
(** [rom] is the 2 KiB monitor; [ram] the image from 0000, zeros without it and after it. *)

val reset : t -> unit
(** RESET: the shadow is back. The RAM keeps its bytes. *)

val region : t -> write:bool -> int -> region
(** What a transfer at an address would reach now. *)

val offer : t -> addr:int -> int -> unit
(** The byte the next unanswered read of the device at [addr] gives; without one it gives ff. *)

val take : t -> transfer list
(** The transfers of {!load8} and {!store8} since the last call, in order. Offered bytes that no read
    took are dropped. *)

val device_writes : t -> (int * int) list
(** Every write {!store8} made above the RAM, as (address, byte), in order. *)

val master_read : t -> int -> int option
(** A read by the second bus master, which releases the shadow as any read of the ROM does: the byte,
    or [None] from a device. *)

val master_write : t -> int -> int -> unit
(** A write by the second master: it reaches the RAM only. *)

val ram_byte : t -> int -> int

val poke : t -> int -> string -> unit
(** Loads bytes into the RAM; [Invalid_argument] outside it. *)
