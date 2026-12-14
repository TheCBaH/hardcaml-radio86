(** A binding applied to a waveform with hwfrp: one master-clock domain, whose samples with [tick]
    high are the T-states fed to the i8080 models and all of whose samples feed {!Commits} and give
    the PPI strobes and the changes of the DMA handshake. A RESET
    seen on any master sample since the last T-state is RESET in the next T-state's frame, so the
    CPU models see a pulse that falls between two ticks. *)

include module type of struct
  include Rk86_stream.Observe
end

type stats = {
  cycles : int;  (** Master clock samples. *)
  tstates : int;
  diagnostics : Hwfrp.Diag.t list;
}

val of_samples :
  ?on_frame:(cycle:Rk86_clock.t -> I8080_trace.Frame.t -> unit) ->
  Profile.binding ->
  Samples.header ->
  decoder
(** {!Rk86_stream.Observe.of_samples} under the snapshot rule of the binding's CPU. *)

val bind_check : Profile.binding -> Hwfrp.Trace.t -> (unit, string list) result
(** Whether every role resolves; an error names each that does not, with its path. *)

val with_events :
  ?watch:int list ->
  ?on_frame:(cycle:Rk86_clock.t -> I8080_trace.Frame.t -> unit) ->
  Profile.binding ->
  Hwfrp.Trace.t ->
  (Events.t Seq.t -> 'a) ->
  ('a * stats, string list) result
(** Observes the trace as the function pulls the events; none is held once pulled. The sequence can
    be traversed once, and what is left unread is still observed. [on_frame] sees each T-state with
    its master cycle before the events it gives are pulled. *)

val fold :
  ?watch:int list ->
  ?on_frame:(cycle:Rk86_clock.t -> I8080_trace.Frame.t -> unit) ->
  init:'a ->
  f:('a -> Events.t -> 'a) ->
  Profile.binding ->
  Hwfrp.Trace.t ->
  ('a * stats, string list) result
(** {!with_events} folded in sample order. *)

type capture = {
  events : Events.t list;
  frames : (Rk86_clock.t * I8080_trace.Frame.t) list;  (** (master cycle, T-state) *)
  stats : stats;
}

val run : ?watch:int list -> Profile.binding -> Hwfrp.Trace.t -> (capture, string list) result
(** {!fold} into lists. *)
