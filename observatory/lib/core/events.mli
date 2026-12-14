(** The decoded events of an observation and their text, a deterministic function of the events, so a
    replay can be compared byte for byte. *)

type t =
  | Bus of Bus.out
  | Instr of Instr.out
  | End of { tstates : Rk86_clock.t; first_t1 : Rk86_clock.t option }
      (** The last event: how many T-states were sampled and the number of the first [T1]. *)

val to_text : t -> string option
val is_instruction : t -> Instr.t option
val transfers : t list -> Bus.cycle list
val instructions : t list -> Instr.t list

val width_of : string -> int
(** The hex digits of the register of that name. *)

val bytes_text : int list -> string
(** As two hex digits each, spaced. *)
