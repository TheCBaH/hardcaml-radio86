(** What ends a run early: a set of events, each of which ends the batch right after the first clock
    that carries it. *)

type kind =
  | Watched_fetch  (** A fetch at an address of the watch set. *)
  | Ppi_read  (** A CPU read of PPI 1. *)

type t

val none : t
val of_list : kind list -> t
val mem : t -> kind -> bool
