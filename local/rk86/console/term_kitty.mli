(** The kitty keyboard protocol's negotiation: probe, push, re-query, pop. Pure: it takes the parser's
    replies and the time, and gives the bytes to write. *)

type mode = On | Off | Auto

val mode_of_string : string -> mode option

type keys =
  | Legacy  (** The terminal's ordinary bytes: no releases. *)
  | Kitty of int  (** Press, repeat and release events, with these flags active. *)

val negotiate : int -> keys
(** What the flags that the terminal reports allow (design 7.1): no reliable releases (flag 2 or 8
    missing), or neither the associated text (16) nor the alternate keys (4), mean [Legacy]. *)

val probe : string
val push : string
val pop : string

type t

val start : mode -> now:float -> ?timeout:float -> unit -> t * string
(** The bytes that begin it, after the alternate screen is entered. [timeout] (200 ms) bounds each
    wait for the terminal's reply. *)

val feed : t -> now:float -> Term_parser.event -> t * string
(** A reply of the terminal; other events are of no interest. A reply that comes after the
    negotiation has settled is dropped. *)

val tick : t -> now:float -> t * string
(** The timeouts. *)

val deadline : t -> float option

val keys : t -> keys option
(** [None] while the negotiation runs. *)

val pushed : t -> bool

val leave : t -> string
(** The pop, if a mode is pushed. *)
