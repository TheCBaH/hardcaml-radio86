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

type mem_view =
  | Physical  (** The RAM at [0000-7FFF] and the monitor ROM at [F800-FFFF]. *)
  | Cpu  (** What a CPU read of each address answers now. *)

type mem_byte =
  | Byte of int
  | Io  (** An address of a device, never read: a read there has effects. *)
  | Unavailable  (** The engine cannot tell, or nothing is mapped. *)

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
  (** Further stop events for the rounds that follow, besides the injector's: any kind, which the
      round then reports in [hits]. *)

  val set_breaks : t -> int list -> unit
  (** The break set of the engine: the addresses where a [Break] stop fires, if asked for with {!also}.
      It replaces the set, and a {!retier} gives it to the engine that takes over. Raises
      [Invalid_argument] for an address out of 0 to 0xffff. *)

  val breaks : t -> int list
  (** The break set, in order. *)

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
    hits : Rk86_session.Stop.t;  (** The stops that fired on the last clock of the run. *)
  }

  val round : ?poll:(t -> Inject.request list) -> ?stop_at:Rk86_clock.t -> ?limit:int -> t -> batch
  (** One round. [poll] is called after the batch is decoded, and its requests go to the boundary
      with the rest. With [stop_at] the round never runs past it, and the boundary at it is final: the
      injector decides nothing there and the requests are dropped. Not to be called with [cycle] at
      or after [stop_at]. [limit] (at least 1) bounds the run like the slice does, and leaves the
      boundary at its end as any other: nothing is dropped. Raises [Invalid_argument] while a
      {!retier} is in flight. *)

  type live_batch = { clocks : int; ms : float; hits : Rk86_session.Stop.t }
  (** As in {!batch}. *)

  val live_round :
    ?poll:(t -> Inject.request list) -> ?stop_at:Rk86_clock.t -> ?limit:int -> t -> live_batch
  (** {!round} without its events and records, which takes less time: the machine, the screen, the log
      and the notes are as after it, and the two can take turns. Only for the [Console] tier: raises
      [Invalid_argument] in the other, before any clock runs. *)

  val boundary : t -> unit
  (** The injector's step at the clock the loop is at, with no run: the requests that wait, the
      scripted items that are due, and no events. *)

  val cells : t -> Cells.t option
  (** The last complete frame, as cells. *)

  val frame_clock : t -> Rk86_clock.t option
  (** The clock that ended the field {!cells} shows. *)

  val take_fresh : t -> Cells.t option
  (** {!cells} when a frame has come since the last call. *)

  val frames : t -> int
  (** The complete frames so far. *)

  val notes : t -> Inject.note list
  (** In order. Besides the injector's, one {!Inject.Unmodelled} for each device since the last
      RESET or Load whose unmodelled features the program used. *)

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

  val mem : t -> mem_view -> addr:int -> len:int -> mem_byte array
  (** The bytes of [len] addresses from [addr], read from the engine the loop has at the call, and
      never stepping it. The CPU view maps [F000-FFFF] to the monitor ROM, mirrored every 2 KiB,
      [8000-EFFF] to [Io], and [0000-0FFF] to the ROM while the engine says the low window is
      shadowed, else the RAM; an engine without that accessor, or without the RAM or the ROM, gives
      [Unavailable] for those addresses, and so does the physical view for addresses with no memory.
      Raises [Invalid_argument] outside 0 to 0x10000. *)

  val tier : t -> Rk86_stream.Samples.tier
  (** The tier of the engine the loop has. *)

  (** {2 Switching the tier} *)

  val set_tier : t -> Rk86_stream.Samples.tier -> (unit, string) result
  (** Changes the tier of the engine at the clock the loop is at, between two rounds. No clock runs:
      the machine, the injector, the log, the notes, the last screen and the break set stay, and the
      decoder goes on as {!Rk86_session.Decode.retier} says. An error (an engine that cannot read its
      RAM, or a {!retier} in flight) leaves the loop as it was. *)

  (** {2 The same by a replay}

      The reference for {!set_tier} in the tests. *)

  type retier

  val retier_start : ?slice:int -> t -> Rk86_stream.Samples.tier -> retier
  (** Freezes the loop at the clock [C] it is at and starts building an engine of that tier, on the
      initial image and the images of the loads, that is to reach [C] by the log of the actions
      applied. Nothing is run yet. While it is in flight {!round} refuses, and {!request} queues as
      it does between rounds. [slice] (the loop's own) is the clocks of the first batch of each
      step. Raises [Invalid_argument] if one is in flight. *)

  val retier_step : retier -> [ `Progress of float | `Done | `Failed of string ]
  (** Runs the replacement engine one batch further, to at most the clock of the next action of the
      log or [C], and decodes it into a decoder of the new tier whose events go nowhere. [`Progress]
      is the share of [C] reached. At [`Done] the engine is at [C], the actions logged at [C] are
      applied, the loop has the new engine and decoder, the old ones are closed, and {!boundary}
      has delivered what was asked meanwhile. [`Failed] is any exception of the replay, after which
      the partial engine is closed, the loop is as it was and {!boundary} has run. Raises
      [Invalid_argument] after either, or after {!retier_cancel}. *)

  val retier_cancel : retier -> unit
  (** Closes the partial engine, thaws the loop as it was at [C] and runs {!boundary}. Nothing if the
      retier has ended. *)

  val frozen : t -> bool
  (** A {!retier} is in flight. *)

  val decoder : t -> Rk86_session.Decode.t
  val close : t -> unit
end
