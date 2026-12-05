(** A signal registry against the declarations of a real waveform of its producer. A registry is the
    paths a producer's signals are bound by (a manifest, or a compiled binding) and, for a top of
    this repository, the ports it leaves unobserved. The check only suggests: nothing is rewritten. *)

type ports = {
  scopes : string list list;  (** The scopes whose declarations are the top's ports. *)
  unobserved : (string * string) list;  (** Ports bound to nothing: the dotted path and why. *)
}

type problem =
  | Unresolved of Discover.probe * int list
      (** No declaration at the registered path has the registered width; the widths it has. *)
  | Unregistered of Ovcd_signals.t  (** A port neither bound nor listed as unobserved. *)
  | Stale of string  (** Listed as unobserved, but not a port of the waveform. *)
  | Both of string  (** Listed as unobserved, but bound. *)
  | No_reason of string  (** Listed as unobserved without saying why. *)
  | No_ports of string list  (** A port scope in which the waveform declares nothing. *)

val check : ?ports:ports -> Discover.probe list -> Ovcd_signals.t list -> problem list
(** Without [ports] (a design that is not ours) only the registered paths are checked. *)

type source =
  | Json_manifest
  | Ocaml_binding  (** Candidates are printed as lines of the binding, to paste. *)

val describe : source -> Ovcd_signals.t list -> problem -> string list
(** The problem, then indented suggestions. *)
