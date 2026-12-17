(** What ends a run early: a set of events, each of which ends the batch right after the first clock
    that carries it. *)

type kind =
  | Watched_fetch  (** A fetch at an address of the watch set. *)
  | Ppi_read  (** A CPU read of PPI 1. *)
  | Accepted_fetch  (** The clock where an opcode fetch is accepted. *)
  | Break  (** The same, for an address of the break set. *)
  | Tick  (** A CPU T-state. *)
  | Frame  (** The end of a field. *)

type t

val bit : kind -> int
(** The bit of the kind in {!to_int}, shared with the C ABI: 1, 2, 4, 8, 0x10 and 0x20 in the order of
    {!kind}. *)

val none : t
val of_list : kind list -> t
val mem : t -> kind -> bool
val union : t -> t -> t
val to_int : t -> int

val of_int : int -> t
(** Raises [Invalid_argument] for a number with a bit that is no kind. *)
