(** The output root shared by the binary and the scripts. *)

val resolve : ?out:string -> unit -> string
(** The absolute root: [out], else [$RK86_OUT], else the repository's [out]. *)

val private_tree : ?out:string -> unit -> string
(** [<root>/rk86/private], which no upload takes. *)

val private_directory : ?out:string -> string -> string
(** [private_tree]/[name], created. Unlike [Rig.private_directory] it does not need Dune. *)
