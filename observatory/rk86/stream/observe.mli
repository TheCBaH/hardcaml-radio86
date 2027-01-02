(** The machine over any source of clocks: each master clock feeds {!Commits} and gives the PPI
    strobes and the changes of the DMA handshake, and those with [tick] high are the T-states fed to
    the i8080 models. A RESET seen on any master sample since the last T-state is RESET in the next
    T-state's frame, so the CPU models see a pulse that falls between two ticks. *)

(** {2 The machine over any source of clocks}

    {!step} is what a waveform's observation runs on each master clock; a producer that is not a
    waveform (an engine's sample stream) runs the same function, so the events of both are alike. *)

type master = {
  commit : bool option;
  write : bool option;
  addr : int option;
  data : int option;
  owner : int option;
  ppi_read : bool option;
  ppi_write : bool option;
  ppi_pa : int option;
  ppi_pb : int option;
  ppi_pc : int option;
  hrq : bool option;
  dack : int option;
  tc : bool option;
  unsupported : int option;
}
(** The roles of the commit record, PPI 1, the DMA handshake and the unmodelled accesses, of one
    master clock. *)

type video = {
  drq : bool option;
  strobe : bool option;  (** [scan]: the raster's position is left *)
  at : Events.scan;  (** the raster and its video, every master clock *)
  fill : Events.fill;
  frame : bool option;
  underrun : bool option;
}
(** The roles of the CRTC, of one master clock. *)

type snapshot = {
  regs : I8080_core.Regs.t;
      (** The registers and flags at the acceptance, [pc] the fetch address. *)
  pc : int;  (** The latched fetch address. *)
  raw_pc : int option;  (** The sampled PC: [pc + 1] for a fetch. *)
  cycle : Rk86_clock.t;  (** The master clock of the sample that accepted the fetch. *)
  epoch : int;  (** [+1] at each RESET rise. *)
}

type state

val init : I8080_core.Snapshot.t -> state

type out = Sample of Rk86_clock.t * I8080_core.Frame.t | Event of Events.t

val fetch : tick:bool -> sync:bool -> dout:int -> a:int -> int option
(** The address of the instruction fetch whose T1 ends in this clock: the CPU tick and SYNC high and
    the status byte [a2] (instruction fetch) on the data bus. *)

(** The addresses whose fetches are reported. *)
module Watch : sig
  val monitor : int list
  (** [entry_getc] (the monitor waits for a key) and the instruction after its wait loop (it has
      taken one), [process_ruslat], the instruction after the F4 check in [check_press_f4], and
      [entry_putc]. *)
end

val step :
  ?watch:int list ->
  cycle:Rk86_clock.t ->
  tick:bool ->
  time:int64 ->
  state ->
  I8080_core.Frame.t * master * video ->
  state * out list
(** One master clock: its [cycle], whether the CPU ticks, and the [time] of its frame. The CPU
    frames, when [tick] is set, carry [time]. With a [watch] set, a clock where {!fetch} gives an
    address of it also gives {!Events.Fetch}, and so does the release of RESET
    ({!Events.Reset_release}); the default is no watch set, and neither. *)

(** The master cycle of each T-state, as the observer keeps them. Exposed for the tests of large
    numbers. *)
module Ticks : sig
  type t

  val empty : t

  val seeded : count:Rk86_clock.t -> t
  (** As [empty], but the next T-state is [count]. *)

  val add : t -> Rk86_clock.t -> t
  (** The next T-state is at that master cycle. *)

  val extend : t -> int -> t
  (** As that many more {!add}, each at the newest run's spacing; raises [Invalid_argument] without a
      run of two T-states. *)

  val cycle : t -> Rk86_clock.t -> Rk86_clock.t
  (** The master cycle of a T-state added. *)
end

val state_snapshot : state -> snapshot option
(** The registers at the last accepted opcode fetch of the {!I8080_core.Snapshot.Fetch_accepted} rule:
    none before the first, and after any master clock with RESET high until the next one. *)

val last : state -> Rk86_clock.t
(** The [cycle] of the last {!step}, 0 before any. *)

val finish : last:Rk86_clock.t -> state -> out list
(** The end of the stream: pending transfers and the CPU's end event are stamped with the cycle
    [last] of the last clock run. *)

(** {2 A stream of samples} *)

type decoder
(** One fold over a whole session: the observer's state carries across batches. *)

val of_samples :
  ?on_frame:(cycle:Rk86_clock.t -> I8080_core.Frame.t -> unit) ->
  snapshot:I8080_core.Snapshot.t ->
  Samples.header ->
  decoder
(** Observes what a producer sends under [header]. Every watched fetch the records tag is reported,
    and RESET releases are ({!Events.Reset_release}, as with a watch set). The [Console] tier has no
    CPU pipeline, bus commits or DMA events; the roles it does not send read as an idle machine.
    The frames of the [Full] tier carry the master cycle as their time. *)

val retier : decoder -> Samples.header -> decoder
(** A decoder of the stream under [header] that goes on at the clock [decoder] is at, after the
    engine changed its tier there. RESET, the epoch and the fill target are carried over; the DMA
    handshake is taken from the next record without an event; the CPU pipeline is new, so T-state
    numbers and instruction indexes count from the switch, there is no {!snapshot} before the next
    accepted fetch, and a bus transfer of the instruction under way gives a note that the capture
    began mid-instruction. [decoder] is left as it was. *)

val decode : decoder -> ?pos:int -> string -> (Events.t list * int, string) result
(** The events of the batch at [pos] (a {!Samples.Writer.finish} result) in order, with markers as
    {!Events.Action} at their place, and the position after it. The batch must begin where the
    last ended (at clock 0 for the first). *)

val live :
  decoder ->
  ?pos:int ->
  string ->
  settled:(unit -> bool) ->
  scan:(Events.scan -> unit) ->
  event:(Events.t -> unit) ->
  (int, string) result
(** As {!decode}, each event given at once and in order; those before an error have been given.
    [scan] gets the scans that came by a shortcut, which most records of a running console take:
    a record with no other event, of a machine out of RESET, while [settled ()] says that the
    caller's models hold nothing back for a later clock. Every other event, scans of the general path
    among them, goes to [event]. Batches may go through {!decode} and [live] in any order. *)

val sampled : decoder -> Rk86_clock.t
(** The clock of the last record, 0 before any. For tests. *)

val snapshot : decoder -> snapshot option
(** {!state_snapshot} of the clocks decoded so far. *)

val close : decoder -> Events.t list
(** The end of the stream: the events {!finish} gives, stamped from the last clock run (one before
    the end of the last batch). *)
