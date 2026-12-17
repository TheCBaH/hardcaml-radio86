(** The debugger's controller: a command, its budget and its stops, driven a round of the console's
    loop at a time. It holds no engine: {!Make} runs it over a loop. *)

type step_kind = Tstate | Instr | Frame

type stop_report =
  | Target of Rk86_session.Stop.t
      (** What the command ran to fired: the stops that fired on its last clock. *)
  | Interrupted of { target : step_kind option; by : Rk86_session.Stop.t }
      (** A breakpoint ended it before its target ([None] for a [Run], which has none but the
          breakpoints): the stops that fired. *)
  | Exhausted of { budget : int }  (** The budget was spent with no stop of the target. *)
  | Paused

type command =
  | Run of int option  (** To a breakpoint or the end of the budget, if there is one. *)
  | Step of step_kind * int option  (** To a T-state, an accepted fetch or the end of a field. *)
  | Pause

val step_budget : int
(** The budget of a step with none given: 16 M clocks, one second of machine time. *)

type t

val create : unit -> t

val breaks : t -> int list
(** The break set, in order. *)

val set_break : t -> int -> bool -> unit
(** Adds an address (0 to 0xffff) or removes it. Takes effect at the next {!Make.turn}. Raises
    [Invalid_argument] for an address out of range. *)

val start : t -> command -> unit
(** Begins the command, replacing the one under way. A budget is at least 1 clock. [Pause] ends
    whatever is under way at the next turn. *)

val active : t -> bool
(** A command is under way. *)

module type LOOP = sig
  type t
  type batch

  val also : t -> Rk86_session.Stop.t -> unit
  val set_breaks : t -> int list -> unit

  val round : ?limit:int -> t -> batch
  (** One round of at most [limit] clocks, which may only step the injector. *)

  val hits : batch -> Rk86_session.Stop.t
  val clocks : batch -> int
end

module Make (L : LOOP) : sig
  val turn : t -> L.t -> [ `More | `Stopped of stop_report ]
  (** One round of the loop for the command under way, with its breakpoints and its target in the
      stops, and no more clocks than its budget has left. The command is done when its target fired,
      or a breakpoint did, or the budget is spent: a stop on the last clock of the budget is a stop,
      not an expiry. Raises [Invalid_argument] with no command under way. *)
end
