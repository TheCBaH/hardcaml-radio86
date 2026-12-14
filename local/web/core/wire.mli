(** The values a worker message is made of, those a structured clone keeps: the backend converts
    them to and from plain JavaScript objects, so that {!Protocol} is tested natively. *)

type t =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Bytes of Bytes.t
  | List of t list
  | Object of (string * t) list

val field : string -> t -> t option
(** The field of an object. *)

val bool : t -> bool option

val int : t -> int option
(** An [Int], or a [Float] with a 32-bit integer value: a JavaScript number is either. *)

val float : t -> float option
val string : t -> string option
val bytes : t -> Bytes.t option
val list : t -> t list option

val show : t -> string
(** For tests and logs; bytes in hex. *)
