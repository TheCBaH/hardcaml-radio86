(** Uncompressed ustar archives of regular files. *)

val write : (string * string) list -> string
(** The archive of files given as name and contents, in order, with no owner and no time. Raises
    [Invalid_argument] for a name that is empty or longer than 100 bytes. *)

val read : string -> ((string * string) list, string) result
(** The files of an archive, in order; directory entries are skipped. An error is a damaged or
    truncated archive, or an entry of another kind. *)
