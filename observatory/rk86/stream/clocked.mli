(** The strobed events come in time order, but those of one master clock list its commits before the
    DMA handshake and the fill target that hold on it. This holds each commit back until an event of a
    later master clock, so a model that sees it knows both. CPU events, which are stamped with the
    T-states they name, pass as they come. *)

type t

val init : t

val is_empty : t -> bool
(** No commit is held. *)

val step : t -> Events.t -> t * Events.t list
(** The events now in order. *)

val finish : t -> Events.t list
(** The commits still held at the end of the capture. *)
