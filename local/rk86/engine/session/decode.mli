(** The caller's fold over a session's batches: the observer's events and the models of
    {!Rk86_stream.Analysis}, which are started afresh from the image of a load at its
    [Load_done] (see {!Rk86_stream.Analysis.rebase}), so a load is seen as the live console saw it
    and an offline decode of a bundle sees the same. *)

type t

type snapshot = Rk86_stream.Observe.snapshot = {
  regs : I8080_core.Regs.t;
      (** The registers and flags at the acceptance, [pc] the fetch address. *)
  pc : int;  (** The latched fetch address. *)
  raw_pc : int option;  (** The sampled PC: [pc + 1] for a fetch. *)
  cycle : Rk86_clock.t;  (** The master clock of the sample that accepted the fetch. *)
  epoch : int;  (** [+1] at each RESET rise. *)
}

type out = {
  events : Rk86_stream.Events.t list;  (** In order, the actions at their places. *)
  records : Rk86_stream.Analysis.record list;
}

val create : ?image:string -> resolve:(sha256:string -> string) -> Rk86_stream.Samples.header -> t
(** [image] is the engine's initial image; [resolve] gives that of each load (a {!Bundle.resolve}, or
    a live session's table). *)

val batch : t -> string -> (out, string) result
(** The next batch of the stream. *)

val close : t -> out
(** The end of the stream, stamped from the clock before the end of the last batch. *)

val analysis : t -> Rk86_stream.Analysis.t
(** The models as the batches so far leave them. *)

val snapshot : t -> snapshot option
(** The registers at the last accepted opcode fetch of the batches so far, for a stop there. None in the
    [Console] tier, before the first fetch, and after any clock with RESET high until the next fetch is
    accepted (a load included). *)
