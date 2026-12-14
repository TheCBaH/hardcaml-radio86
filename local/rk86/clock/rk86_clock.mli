(** A master clock of the machine, or a number of them: never negative. The range is the backend's:
    [max_int] in the native implementation, 2{^53} - 1 in the float one. An operation that would
    leave it raises [Invalid_argument]. Run lengths stay [int]. *)

type t

val zero : t
val of_int : int -> t

val to_int : t -> int
(** Raises if the value does not fit the backend's [int]. *)

val add_int : t -> int -> t
val add : t -> t -> t
val mul_int : t -> int -> t

val diff : t -> t -> int
(** [diff a b] is [a - b]; raises beyond the backend's [int]. *)

val delta : t -> t -> t
(** [delta later earlier]; raises if negative. *)

val capped : t -> t -> cap:int -> int
(** [capped later now ~cap] is [0] when [later] is not after [now], else the clocks from [now] to
    [later], at most [cap]. *)

val compare : t -> t -> int
val equal : t -> t -> bool

module O : sig
  val ( = ) : t -> t -> bool
  val ( <> ) : t -> t -> bool
  val ( < ) : t -> t -> bool
  val ( <= ) : t -> t -> bool
  val ( > ) : t -> t -> bool
  val ( >= ) : t -> t -> bool
end

val to_string : t -> string
(** Decimal, the same on every backend. *)

val of_string : string -> t option
(** Decimal digits only; [None] for anything else or out of range. *)

val of_int64 : int64 -> t
val to_int64 : t -> int64
