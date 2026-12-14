(** A host keyboard as {!Rk86_console_core.Inject} requests: a table of the physical codes holding
    each key of the RK86, so that two codes of one key press it once and release it once. *)

type t

val empty : t

val map :
  code:string ->
  key:string ->
  ctrl:bool ->
  (Rk86_console_core.Inject.key * Rk86_console_core.Inject.key option) option
(** What a [KeyboardEvent] stands for, from its [code] and [key]: the key at that place, with no
    modifier, and what a tap would type to the monitor. The latter is the fixed key, or the character
    [key] with its own modifiers, as {!Rk86_console_core.Keymap} maps them; none for Shift and Ctrl.
    [None] for a code with no key on the RK86. *)

val down :
  t ->
  code:string ->
  physical:Rk86_console_core.Inject.key ->
  monitor:Rk86_console_core.Inject.key option ->
  t * Rk86_console_core.Inject.request list
(** A [Down] when the key gains its first holder. A code already held is ignored, as a repeat. *)

val up : t -> code:string -> t * Rk86_console_core.Inject.request list
(** An [Up] of the key given at that code's [down], when its last holder goes. *)

val blur : t -> t * Rk86_console_core.Inject.request list
(** Every holder lets go. *)

val holders : t -> (Rk86_console_core.Inject.key * string list) list
(** The held keys and their codes, ordered by the oldest code of each still held. *)
