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

type live_out = {
  controls : Rk86_stream.Events.t list;  (** The events but the scans of the display, in order. *)
  fields : Rk86_stream.Raster.frame list;  (** Every {!Rk86_stream.Analysis.Field}, in order. *)
}

val create : ?image:string -> resolve:(sha256:string -> string) -> Rk86_stream.Samples.header -> t
(** [image] is the engine's initial image; [resolve] gives that of each load (a {!Bundle.resolve}, or
    a live session's table). *)

val retier : t -> Rk86_stream.Samples.header -> ram:string -> t
(** A decoder for the batches after the engine's {!Engine.S.set_tier}, at the clock [t] is at:
    [header] is the engine's new one and [ram] its RAM from 0000 at that clock. [t] is left as it
    was. See {!Rk86_stream.Observe.retier} and {!Rk86_stream.Analysis.retier} for what carries
    over: T-state numbers and instruction indexes count from the switch, and in the [Full] tier the
    first events may hold one note that the capture began mid-instruction. *)

val batch : t -> string -> (out, string) result
(** The next batch of the stream. *)

val live_batch : t -> string -> (live_out, string) result
(** As {!batch}, for a caller that only needs these: a running console's. It leaves the models as
    {!batch} does, so that the two can take turns and {!retier} can follow either. After an error the
    decoder is of no more use. *)

val close : t -> out
(** The end of the stream, stamped from the clock before the end of the last batch. *)

val analysis : t -> Rk86_stream.Analysis.t
(** The models as the batches so far leave them. *)

val snapshot : t -> snapshot option
(** The registers at the last accepted opcode fetch of the batches so far, for a stop there. None in the
    [Console] tier, before the first fetch, and after any clock with RESET high until the next fetch is
    accepted (a load included). *)
