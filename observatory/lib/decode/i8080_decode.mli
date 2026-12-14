(** Rivet's i8080 tables and text, over the standard library's types. *)

val length : int -> int
(** The bytes of the instruction that starts with this opcode. *)

val canonical : origin:int -> string -> string option
(** Rivet's canonical listing of the bytes placed at [origin]; [None] if it rejects them. *)
