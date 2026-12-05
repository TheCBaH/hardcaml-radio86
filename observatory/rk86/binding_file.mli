(** A binding as JSON, ["rk86-manifest/1"]: generated into an export bundle, or written by hand for a
    producer that is not compiled in ([--manifest]). Each role carries its width, so the file records
    the logical profile it was made with; a role that is missing, unknown or of another width is an
    error. *)

type t = {
  binding : Profile.binding;
  trace : I8080_trace.Manifest.trace_ref option;  (** Set in an export. *)
}

val format : string
val to_string : t -> string
val of_string : ?file:string -> string -> (t, string) result
val load : string -> (t, string) result
