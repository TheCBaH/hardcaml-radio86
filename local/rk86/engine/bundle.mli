(** {!Rk86_session.Bundle} and its files: the directory [<private tree>/sessions/<name>] holds
    [session.log] and [images/<sha256>.bin]. *)

include module type of struct
  include Rk86_session.Bundle
end

val directory : private_tree:string -> name:string -> string
(** [<private_tree>/sessions/<name>]. *)

val open_ : string -> (t, string) result
(** The bundle in a directory. An error names the digest of an image that is missing or does not
    match its name. *)

val of_files : session:string -> images:string list -> (t, string) result
(** The log in a file and the images in files, found by their digests ({!make}). *)

val save : dir:string -> Session.t -> images:string list -> (unit, string) result
(** Writes the bundle into [dir], which is made and must be new. The images are checked as by
    {!make}. *)
