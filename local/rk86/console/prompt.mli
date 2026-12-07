(** A line typed to the console after a command, such as the file of Ctrl-] l. *)

type t = string
(** The text so far. *)

type result = Editing of t | Done of t | Cancelled

val feed : t -> Term.Parser.event -> result
(** Characters append, Backspace deletes the last one, Ctrl-U clears the line, Enter ends it (an empty
    line cancels) and Esc cancels. Releases and the keys that are no text change nothing. *)
