(** SHA-256, pure OCaml (no C stubs), for pinning traces in exported manifests. *)

val hex : string -> string

type t
(** The hash of bytes given in pieces. *)

val init : unit -> t

val feed : t -> Bytes.t -> int -> int -> unit
(** [feed t b off len] adds [len] bytes of [b] from [off]. *)

val finish : t -> string
(** As {!hex} of everything fed; [t] cannot be used after. *)
