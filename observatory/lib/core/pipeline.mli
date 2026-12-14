(** The models chained: bus, then instructions and registers. Pure: the same frames give the same events,
    whether they come from a waveform through hwfrp ({!Observe}), from a hand-written trace or from a
    recorded sample file. *)

type t

val init : Snapshot.t -> t
val step : t -> Frame.t -> t * Events.t list
val finish : t -> Events.t list
val run : Snapshot.t -> Frame.t Seq.t -> Events.t list
