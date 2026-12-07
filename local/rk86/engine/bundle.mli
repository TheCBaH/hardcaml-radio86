(** A session and its images, verified: the directory [<private tree>/sessions/<name>] holds
    [session.log] and [images/<sha256>.bin]. Every image the log names is checked against its digest
    before anything runs; the bundle is the decoding side's source of images, never the observatory's. *)

type t

val directory : private_tree:string -> name:string -> string
(** [<private_tree>/sessions/<name>]. *)

val make : Session.t -> images:string list -> (t, string) result
(** The log with the images given as contents, found by their digests; an extra one is ignored. An
    error names the first digest of the log that none has. *)

val open_ : string -> (t, string) result
(** The bundle in a directory. An error names the digest of an image that is missing or does not
    match its name. *)

val of_files : session:string -> images:string list -> (t, string) result
(** The log in a file and the images in files, found by their digests ({!make}). *)

val save : dir:string -> Session.t -> images:string list -> (unit, string) result
(** Writes the bundle into [dir], which is made and must be new. The images are checked as by
    {!make}. *)

val session : t -> Session.t

val resolve : t -> sha256:string -> string
(** The image of a digest the log names. Raises [Invalid_argument] for any other. *)
