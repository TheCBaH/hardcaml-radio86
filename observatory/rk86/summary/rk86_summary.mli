(* What an RK86 run publishes about itself, <output directory>/rk86/summary/<name>.json:
     {"case":"boot","counts":{"frames":2},"match":true,"ranges":[{"first":0,"last":30207}]}
   CI uploads these files, so their one shape is part of the publication boundary: names are lower-case
   identifiers of at most 40 characters and the rest numbers and a boolean, with no field for free text.
   At most 16 ranges of addresses (first <= last <= 65535) and 16 counts (natural numbers up to 1e15). *)

type range = { first : int; last : int }

type t = {
  case : string;
  counts : (string * int) list;  (** by name, each once *)
  matched : bool;  (** the member [match] *)
  ranges : range list;
}

val of_string : string -> t option
(** One document of that shape, without unknown or repeated members. No reason is given: it would quote the
    text. *)

val to_string : t -> (string, string) result
(** The one rendering, a line; [Error] outside the limits. *)

val write : out:string -> t -> (unit, string) result
(** [<out>/rk86/summary/<case>.json], creating the directories; nothing is written on [Error]. *)
