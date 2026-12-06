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

val bind_check : Profile.binding -> Hwfrp.Trace.t -> (unit, string list) result
(** Whether every role resolves; an error names each that does not, with its path. *)

val fold :
  ?on_frame:(cycle:int -> I8080_trace.Frame.t -> unit) ->
  init:'a ->
  f:('a -> Events.t -> 'a) ->
  Profile.binding ->
  Hwfrp.Trace.t ->
  ('a * stats, string list) result
(** The events folded in sample order; none is held. [on_frame] sees each T-state with its master
    cycle before the events it gives. *)

type capture = {
  events : Events.t list;
  frames : (int * I8080_trace.Frame.t) list;  (** (master cycle, T-state) *)
  stats : stats;
}

val run : Profile.binding -> Hwfrp.Trace.t -> (capture, string list) result
(** {!fold} into lists. *)
