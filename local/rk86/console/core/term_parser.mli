(** An incremental parser of a terminal's input: bytes in, key events out. It resumes across reads,
    resolves a lone Esc by timeout, and understands the legacy CSI and SS3 forms and the three forms of
    the kitty keyboard protocol (CSI u, the functional-key form and the tilde form, all with
    [;modifiers:event] and the associated text). Times are in seconds from any clock. *)

type code =
  | Char of int  (** The unicode code point of the unshifted key. *)
  | Enter
  | Tab
  | Backspace
  | Escape
  | Up
  | Down
  | Left
  | Right
  | Home
  | End
  | Insert
  | Delete
  | Page_up
  | Page_down
  | F of int
  | Other of int  (** A kitty key code with no name here: keypad, media and modifier keys. *)

type kind = Press | Repeat | Release

type key = {
  code : code;
  shifted : int option;  (** The shifted alternate key (kitty flag 4). *)
  base : int option;  (** The key on the standard layout (kitty flag 4). *)
  mods : int;  (** The modifier bits, as in {!shift}. *)
  text : int list;  (** The code points the key types (kitty flag 16, or the legacy byte). *)
}

val shift : int
val alt : int
val ctrl : int

val has : int -> int -> bool
(** [has mods bit]. *)

type event =
  | Key of kind * key
  | Text_only of int list  (** Text with key code 0: no physical key. *)
  | Kitty_flags of int  (** The reply [CSI ? flags u]. *)
  | Attributes of int list  (** The reply to [CSI c]. *)
  | Cursor of { row : int; column : int }  (** The reply to [CSI 6n]. *)

type t

val create : ?esc_timeout:float -> unit -> t
(** [esc_timeout] defaults to 25 ms. *)

val feed : t -> now:float -> string -> event list
(** The events completed by bytes read at [now]. *)

val flush : t -> now:float -> event list
(** The events that [esc_timeout] resolves: a lone Esc, or the Esc of a sequence that never ended. *)

val deadline : t -> float option
(** When {!flush} next has something to resolve. *)

val pending : t -> int
(** The bytes held for the rest of a sequence. *)

val to_string : event -> string
(** For tests and logs. *)
