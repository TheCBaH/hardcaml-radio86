(** From terminal keys to {!Inject} requests (design 7.2): the RK86 key and modifiers that the monitor
    decodes to the character typed, the fixed keys, and the Ctrl-] prefix commands. The same function
    serves the legacy bytes and the kitty events: a character comes from the event's text, else its
    shifted alternate key, else the base key with the modifiers as they are. *)

type command = Quit | Reset | Load | Speed | Save | Policy  (** The session. *)

type config = {
  clear : Term_parser.code;  (** The key of STR. *)
  ruslat : Term_parser.code;  (** The key of RUS/LAT. *)
}

val default : config
(** F6 and F7. *)

val key_of_char : int -> Inject.key option
(** The key of a printable character, by its code point: letters in either case are the unshifted
    Latin key (a shifted letter is Cyrillic on the monitor), punctuation and digits their key with or
    without SS. [None] for what the monitor cannot type. *)

val ctrl_of_char : int -> Inject.key option
(** The key of a character typed with Ctrl: US with a key of the matrix, PS for Ctrl-J. *)

val printable : (int * Inject.key) list
(** Every character {!key_of_char} knows, for tests. *)

val control : (string * int) list
(** The keys of lines 0 and 1 of the matrix that the terminal's keys reach, with the code the
    monitor gives each: names of {!Rk86_spec.Keys}. *)

type out =
  | Request of Inject.request
  | Command of command
  | Cancelled  (** The key after Ctrl-] that is no command. *)
  | Unsupported of string  (** A key or character the RK86 does not have. *)

type t

val create : ?config:config -> releases:bool -> unit -> t
(** [releases]: the terminal reports releases (kitty). Without them, every press and repeat is a
    {!Inject.Tap}; with them, a press is a {!Inject.Press} and its release the matching
    {!Inject.Release}, the key chosen at the press being the one released. *)

val feed : t -> Term_parser.event -> t * out list

val prefix : t -> bool
(** Ctrl-] was pressed and the command key is awaited. *)

val held : t -> Inject.key list
