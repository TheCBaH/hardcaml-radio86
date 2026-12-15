(** A session and its images, verified in memory: every image the log names is checked against its
    digest before anything runs; the bundle is the decoding side's source of images, never the
    observatory's. *)

type t

val make : Session.t -> images:string list -> (t, string) result
(** The log with the images given as contents, found by their digests; an extra one is ignored. An
    error names the first digest of the log that none has. *)

val load : (string -> (string option, string) result) -> (t, string) result
(** The bundle whose files [find] gives by name, [session.log] and [images/<sha256>.bin]; [None] is
    a file it has not. An error names the digest of an image that is missing or does not match its
    name. *)

val entries : t -> (string * string) list
(** The files {!load} reads, as names and contents. *)

val session : t -> Session.t

val resolve : t -> sha256:string -> string
(** The image of a digest the log names. Raises [Invalid_argument] for any other. *)
