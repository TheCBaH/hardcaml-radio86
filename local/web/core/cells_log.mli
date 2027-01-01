(** Frames as bytes and as text: what the protocol sends and what a browser run records, for a native
    replay to compare with. *)

val pack : Rk86_console_core.Cells.t -> Bytes.t * Bytes.t
(** A byte per cell, row by row: its code ([ff] for none) and its attributes, bits 0 to 3 for blank,
    reverse, underline and highlight. *)

val line : Rk86_clock.t -> Rk86_console_core.Cells.t -> string
(** One frame and the clock that ended its field, as a line with no newline:
    [<clock> <rows> <columns> <row>,<column>|- <codes in hex> <attributes in hex>]. *)

val parse : string -> ((Rk86_clock.t * Rk86_console_core.Cells.t) list, string) result
(** The frames of a text of such lines. An error names the line. *)

val same :
  expected:(Rk86_clock.t * Rk86_console_core.Cells.t) list ->
  (Rk86_clock.t * Rk86_console_core.Cells.t) list ->
  (int, string) result
(** How many frames there are when the two lists are equal, [expected] in the order of its clocks.
    Else an error names the first frame that is missing, not expected or different. *)
