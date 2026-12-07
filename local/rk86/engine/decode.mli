(** The caller's fold over a session's batches: the observer's events and the models of
    {!Rk86_observe.Analysis}, which are started afresh from the image of a load at its
    [Load_done] (see {!Rk86_observe.Analysis.rebase}), so a load is seen as the live console saw it
    and an offline decode of a bundle sees the same. *)

type t

type out = {
  events : Rk86_observe.Events.t list;  (** In order, the actions at their places. *)
  records : Rk86_observe.Analysis.record list;
}

val create : ?image:string -> resolve:(sha256:string -> string) -> Rk86_observe.Samples.header -> t
(** [image] is the engine's initial image; [resolve] gives that of each load (a {!Bundle.resolve}, or
    a live session's table). *)

val batch : t -> string -> (out, string) result
(** The next batch of the stream. *)

val close : t -> out
(** The end of the stream, stamped from the clock before the end of the last batch. *)

val analysis : t -> Rk86_observe.Analysis.t
(** The models as the batches so far leave them. *)
