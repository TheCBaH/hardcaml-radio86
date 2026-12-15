(** The tapes the site hosts, by name, as [PROVENANCE.md] records them. *)

type t = { name : string; path : string;  (** Of its file in the site. *) sha256 : string }

val all : t list
val find : string -> t option

val read : t -> string -> (Rk86_spec.Tape.t, string) result
(** The tape in the bytes of its file, which must have its digest. *)
