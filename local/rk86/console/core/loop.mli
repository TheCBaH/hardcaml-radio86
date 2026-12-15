(** The console's loop over an engine (design 9): rounds of at most one slice of master clocks, each
    ended where the injector asks, never past its next deadline or the next scripted item. After every
    round, empty ones included, the batch is decoded and the injector steps at its end clock, with the
    events first, then the deadlines, then the requests; its actions are applied before the next run, so
    they take effect at that clock. A round never runs zero clocks: when something is due at the clock
    the loop is at, the injector steps without a run. *)

type item =
  | Request of Inject.request  (** Goes through the injector, at the boundary of its clock. *)
  | Action of Rk86_session.Session.action
      (** Applied as it stands, as a replay does: a line of a session log. *)

module Make (E : Rk86_session.Engine.S) : sig
  type t

  val create :
    ?tier:Rk86_stream.Samples.tier ->
    ?watch:int list ->
    ?config:Inject.config ->
    ?image:string ->
    ?images:(sha256:string -> string) ->
    ?slice:int ->
    ?adaptive:bool ->
    ?budget_ms:float ->
    now_ms:(unit -> float) ->
    unit ->
    t
  (** Default tier [Console], the monitor's watch set, [slice] 160,000 clocks (10 ms at 16 MHz),
      [adaptive] on, with a wall budget of 10 ms a round. With [adaptive] off the slice stays what it
      is, so a run is the same on any machine. [now_ms] is the wall clock in milliseconds. *)

  val cycle : t -> Rk86_clock.t
  val inject : t -> Inject.t
  val configure : t -> Inject.config -> unit
  val slice : t -> int
  val set_slice : t -> int -> unit

  val also : t -> Rk86_session.Stop.t -> unit
  (** Further stop events for the rounds that follow, besides the injector's. *)

  val request : t -> Inject.request -> unit
  (** Delivered at the end of the next round. *)

  val load : t -> image:string -> entry:int -> string
  (** A tape loaded into the running machine: the image becomes known to the engine, a [Load] and the
      keys that launch [entry] are requested together, and the digest is given. *)

  val script : t -> at:Rk86_clock.t -> item -> unit
  (** Delivered at the boundary of clock [at], or the next one if it has passed. *)

  type batch = {
    events : Rk86_stream.Events.t list;
    records : Rk86_stream.Analysis.record list;
    clocks : int;  (** Run in this round: 0 when only the injector stepped. *)
    ms : float;  (** The wall time of the run and its decoding, in milliseconds. *)
  }

  val round : ?poll:(t -> Inject.request list) -> ?stop_at:Rk86_clock.t -> t -> batch
  (** One round. [poll] is called after the batch is decoded, and its requests go to the boundary
      with the rest. With [stop_at] the round never runs past it, and the boundary at it is final: the
      injector decides nothing there and the requests are dropped. Not to be called with [cycle] at
      or after [stop_at]. *)

  val cells : t -> Cells.t option
  (** The last complete frame, as cells. *)

  val frame_clock : t -> Rk86_clock.t option
  (** The clock that ended the field {!cells} shows. *)

  val take_fresh : t -> Cells.t option
  (** {!cells} when a frame has come since the last call. *)

  val frames : t -> int
  (** The complete frames so far. *)

  val notes : t -> Inject.note list
  (** In order. *)

  val take_notes : t -> Inject.note list
  (** The notes since the last call, in order. *)

  val lines : t -> Rk86_session.Session.line list
  (** The log so far, in order. *)

  val session : t -> Rk86_session.Session.t
  (** The log with its stop: at the clock the engine has reached, or the next one when an action was
      taken there. *)

  val stop_clock : t -> Rk86_clock.t

  val images : t -> string list
  (** The contents of the images the log names. *)

  val initial : t -> string

  val ram : t -> (int -> int) option
  (** The byte at an address, where the engine can read the RAM. *)

  val decoder : t -> Rk86_session.Decode.t
  val close : t -> unit
end
