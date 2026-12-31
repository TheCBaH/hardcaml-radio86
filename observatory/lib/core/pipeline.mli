(** The models chained: bus, then instructions and registers. Pure: the same frames give the same events,
    whether they come from a waveform through hwfrp ({!Observe}), from a hand-written trace or from a
    recorded sample file. *)

type t

val init :
  ?count:Rk86_clock.t -> ?idx:Rk86_clock.t -> ?epoch:int -> ?in_reset:bool -> Snapshot.t -> t
(** [count], the T-states before the first, and [idx], the first instruction's, are 0 but in a test of
    large numbers. With [epoch] the capture begins in that epoch with RESET at [in_reset] (default
    low), see {!Bus.resume}. *)

val step : t -> Frame.t -> t * Events.t list
val snapshot : t -> Instr.snapshot option
val finish : t -> Events.t list
val run : Snapshot.t -> Frame.t Seq.t -> Events.t list
