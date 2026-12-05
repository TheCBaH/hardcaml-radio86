(** The manifest bound to a waveform with hwfrp, sampled once per T-state, and fed to {!Pipeline}. A path of
    the manifest that the trace does not have, or a width that differs, is an error naming every such
    probe: nothing is defaulted. *)

type stats = {
  tstates : int;
  enabled : int;
      (** Samples where the clock's enable was high: one per T-state, so equal to [tstates]. *)
  diagnostics : Hwfrp.Diag.t list;
      (** What the bindings reported, then one per kind of signal behaviour (never driven, constant, unknown at the end). *)
}

type result = {
  events : Events.t list;
  frames : Frame.t list;  (** Empty unless requested. *)
  tstates : int;  (** As in {!stats}, like the two below. *)
  enabled : int;
  diagnostics : Hwfrp.Diag.t list;
}

val bind_check : Manifest.t -> Hwfrp.Trace.t -> (unit, string list) Stdlib.result
(** Whether every probe of the manifest resolves, found in one pass ([Hwfrp.Bind.collect]). *)

val pins :
  Manifest.t -> Hwfrp.Trace.t -> Hwfrp.Net.t -> 'c Hwfrp.Clock.t -> (Frame.t, 'c) Hwfrp.Sig.t
(** The pins and registers of the manifest bound on [clk]: the current sample as a frame whose [n]
    and [time] are zero, for an observer with its own clock domain. Call {!bind_check} first. *)

val with_events :
  ?on_frame:(Frame.t -> unit) ->
  Manifest.t ->
  Hwfrp.Trace.t ->
  (Events.t Seq.t -> 'a) ->
  ('a * stats, string list) Stdlib.result
(** Observes the trace as the function pulls the events; none is held once pulled, so the memory used
    does not grow with the trace. The sequence can be traversed once, and what is left unread is still
    observed. [on_frame] sees each T-state sample before the events it gives are pulled. *)

val fold :
  ?on_frame:(Frame.t -> unit) ->
  init:'a ->
  f:('a -> Events.t -> 'a) ->
  Manifest.t ->
  Hwfrp.Trace.t ->
  ('a * stats, string list) Stdlib.result
(** The events folded in order, as {!with_events} gives them. *)

val run : ?frames:bool -> Manifest.t -> Hwfrp.Trace.t -> (result, string list) Stdlib.result
(** {!fold} into a list. *)
