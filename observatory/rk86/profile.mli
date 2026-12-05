(** The Radio-86RK trace profile. Its CPU part is the logical profile of [local/manifest.json]; in
    the machine several of those pins are internal, so each waveform producer has a binding of its
    own. Two samplers read one trace: CPU frames where [tick] is high, and every master clock for
    the commit record and RESET. *)

val id : string
(** ["rk86/1"] *)

type binding = {
  name : string;  (** What [--binding] selects. *)
  description : string;
  rule : I8080_trace.Manifest.rule;  (** The producer's sampling edge of the master clock. *)
  paths : string Roles.t;  (** Dotted paths in the producer's waveform. *)
}

val path : string -> string list

val probes : binding -> I8080_trace.Discover.probe list
(** Every role, under its name in {!Roles}. *)

val cpu_manifest : binding -> I8080_trace.Manifest.t
(** The CPU part as the manifest the i8080 observation binds. *)
