(** A binding applied to a waveform with hwfrp: one master-clock domain, whose samples with [tick]
    high are the T-states fed to the i8080 models and all of whose samples feed {!Commits} and give
    the PPI strobes and the changes of the DMA handshake. A RESET
    seen on any master sample since the last T-state is RESET in the next T-state's frame, so the
    CPU models see a pulse that falls between two ticks. *)

type stats = {
  cycles : int;  (** Master clock samples. *)
  tstates : int;
  diagnostics : Hwfrp.Diag.t list;
}

(** {2 The machine over any source of clocks}

    {!step} is what {!with_events} runs on each master clock of a waveform; a producer that is not a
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
}
(** The roles of the commit record, PPI 1 and the DMA handshake, of one master clock. *)

type video = {
  drq : bool option;
  strobe : bool option;  (** [scan]: the raster's position is left *)
  at : Events.scan;  (** the raster and its video, every master clock *)
  fill : Events.fill;
  frame : bool option;
  underrun : bool option;
}
(** The roles of the CRTC, of one master clock. *)

type state

val init : I8080_trace.Manifest.snapshot -> state

type out = Sample of int * I8080_trace.Frame.t | Event of Events.t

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
  cycle:int ->
  tick:bool ->
  time:int64 ->
  state ->
  I8080_trace.Frame.t * master * video ->
  state * out list
(** One master clock: its [cycle], whether the CPU ticks, and the [time] of its frame. The CPU
    frames, when [tick] is set, carry [time]. With a [watch] set, a clock where {!fetch} gives an
    address of it also gives {!Events.Fetch}, and so does the release of RESET
    ({!Events.Reset_release}); the default is no watch set, and neither. *)

val finish : last:int -> state -> out list
(** The end of the stream: pending transfers and the CPU's end event are stamped with the cycle
    [last] of the last clock run. *)

(** {2 A stream of samples} *)

type decoder
(** One fold over a whole session: the observer's state carries across batches. *)

val of_samples :
  ?on_frame:(cycle:int -> I8080_trace.Frame.t -> unit) ->
  Profile.binding ->
  Samples.header ->
  decoder
(** Observes what a producer sends under [header]. Every watched fetch the records tag is reported,
    and RESET releases are ({!Events.Reset_release}, as with a watch set). The [Console] tier has no
    CPU pipeline, bus commits or DMA events; the roles it does not send read as an idle machine.
    The frames of the [Full] tier carry the master cycle as their time. *)

val decode : decoder -> ?pos:int -> string -> (Events.t list * int, string) result
(** The events of the batch at [pos] (a {!Samples.Writer.finish} result) in order, with markers as
    {!Events.Action} at their place, and the position after it. The batch must begin where the
    last ended (at clock 0 for the first). *)

val close : decoder -> Events.t list
(** The end of the stream: the events {!finish} gives, stamped from the last clock run (one before
    the end of the last batch). *)

val bind_check : Profile.binding -> Hwfrp.Trace.t -> (unit, string list) result
(** Whether every role resolves; an error names each that does not, with its path. *)

val with_events :
  ?watch:int list ->
  ?on_frame:(cycle:int -> I8080_trace.Frame.t -> unit) ->
  Profile.binding ->
  Hwfrp.Trace.t ->
  (Events.t Seq.t -> 'a) ->
  ('a * stats, string list) result
(** Observes the trace as the function pulls the events; none is held once pulled. The sequence can
    be traversed once, and what is left unread is still observed. [on_frame] sees each T-state with
    its master cycle before the events it gives are pulled. *)

val fold :
  ?watch:int list ->
  ?on_frame:(cycle:int -> I8080_trace.Frame.t -> unit) ->
  init:'a ->
  f:('a -> Events.t -> 'a) ->
  Profile.binding ->
  Hwfrp.Trace.t ->
  ('a * stats, string list) result
(** {!with_events} folded in sample order. *)

type capture = {
  events : Events.t list;
  frames : (int * I8080_trace.Frame.t) list;  (** (master cycle, T-state) *)
  stats : stats;
}

val run : ?watch:int list -> Profile.binding -> Hwfrp.Trace.t -> (capture, string list) result
(** {!fold} into lists. *)
