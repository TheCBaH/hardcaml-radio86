(** What a console action does to an engine; {!Session} takes the others in. *)
type action = Keys of { keys : int64; modifiers : int }

module type S = sig
  type t

  val create : tier:Rk86_observe.Samples.tier -> ?watch:int list -> image:string -> unit -> t
  (** The machine under RESET, with [image] (from 0000, zeros after it) in the RAM. [watch] is the
      set of fetch addresses to tag, default {!Rk86_observe.Observe.Watch.monitor}. Clock 0 is the
      first under RESET, which falls at {!Rk86.Sim.reset_clocks}. *)

  val header : t -> Rk86_observe.Samples.header

  val header_bytes : t -> string
  (** The encoded header, to write once before the first batch. *)

  val apply : t -> action -> unit
  (** Schedules [action] from the next clock to run, {!cycle}, and marks it in the stream. The
      machine does not step. *)

  val run : t -> clocks:int -> ?stop:Stop.t -> unit -> string
  (** Steps and observes up to [clocks] (at least 1) master clocks, fewer when a [stop] event ends
      the run: the batch ends right after the first clock that carries it. The batch is encoded as
      {!Rk86_observe.Samples.Writer.finish} gives it. *)

  val cycle : t -> int
  (** The next master clock to run: the exclusive end of the last batch. *)

  val ram : t -> (int -> int) option
  (** The byte at an address, where the engine can read the RAM. *)

  val close : t -> unit
end
