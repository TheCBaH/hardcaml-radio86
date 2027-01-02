(** The web console's worker: the console's loop over an engine, driven by {!Protocol} messages. It
    starts at [hello], then runs a round at a time, posts each new frame with its end clock, and
    hands control back to its host between rounds, at the pace of {!Rk86_console_core.Pacer}.

    An exception of a turn or of a command ends the machine: the worker says so with an [error] and a
    [failed] status, runs no more, and answers everything but [export] with an [error]. *)

module type Host = sig
  val backend : string
  val build : string
  val now_ms : unit -> float
  val post : Wire.t -> unit

  val defer : float -> (unit -> unit) -> unit
  (** Runs the function once that many milliseconds have passed and the messages that wait have been
      handled; 0 waits for the messages only. *)

  val fetch : string -> ((string, string) result -> unit) -> unit
  (** The bytes of a file of the site, by its path there, or why there are none. *)
end

module Make (_ : Rk86_session.Engine.S) (_ : Host) : sig
  type t

  val create : ?live:bool -> ?on_round:(live:bool -> unit) -> unit -> t
  (** [live], false by default, runs the machine without the debugger by
      {!Rk86_console_core.Loop.Make.live_round}. What the page gets is the same either way. [on_round] is
      told of each such round which way it went. Both are for tests: the site gives neither. *)

  val receive : t -> Wire.t -> unit
  (** A message of the page. One that is no {!Protocol.to_worker}, or comes before [hello], is
      answered with [error]. *)
end
