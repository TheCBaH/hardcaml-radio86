(** An RK86 tape image: an optional [E6], the start and end addresses (big-endian), the payload of
    [end - start + 1] bytes, and a trailer, one or more [00] then [E6 hi lo], holding the checksum of the payload. *)

type trailer =
  | Verified of int  (** the trailer is there and its checksum is the payload's *)
  | Absent

type t = { start : int; end_ : int; payload : string; trailer : trailer; warnings : string list }

val checksum : string -> int
(** The tape checksum (rk86-js [rk86_check_sum.ts]): every byte but the last adds itself to both
    halves of a 16-bit sum, the last only to the low half. The empty string gives [0]. *)

val parse : ?lenient:bool -> string -> (t, string) result
(** Everything is checked before a result is given: the header is whole, [start <= end], the range
    is in RAM ([0000]-[7FFF]), the payload is whole, and what follows it is the trailer with the
    right checksum or nothing. Other trailing bytes are an error, kept as a warning if [lenient]. A
    missing trailer, and a range that reaches the monitor's work area and video RAM
    ([7600]-[7FFF]), are warnings. A trailer with the wrong checksum is always an error. *)

val image : t -> string
(** The 32 KiB RAM image of the tape: zeros, with the payload from [start]. The one policy of every
    engine and reference run for loading a tape. *)
