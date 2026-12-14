(** The screen as the CRTC shows it: one frame for each field, from the scanout latched at every
    position of every line of it. A cell's code is that of its first line; blanking, underline,
    reverse, highlight and the cursor are per line. RESET drops the field being scanned. *)

type frame = {
  field : int option;
  first : Rk86_clock.t;  (** The master cycle of the first scan. *)
  cycle : Rk86_clock.t;  (** The master cycle of the strobe that ends the field. *)
  rows : int;
  lines : int;  (** Of a row. *)
  columns : int;
  complete : bool;  (** Every position of the geometry was scanned. *)
  scans : Events.scan option array;
}

type t

val init : t
val step : t -> Events.t -> t * frame list
val scan : frame -> row:int -> line:int -> column:int -> Events.scan option

val codes : frame -> row:int -> int option array
(** [None]: not scanned, or unknown. *)

val cursor : frame -> (int * int) option
(** Row and column of the cell that shows the cursor on some line; none in a field in which it
    blinks off. *)

val glyph : int option -> string
(** A code in the character set of the RK86 font, as UTF-8: ASCII up to [5f], then the Cyrillic
    capitals of KOI-7. Code 0 is a space, the other graphics below [20] one shade, unknown [~]. *)

val line : int option array -> string
(** The glyphs of a row of codes. *)

val text : frame -> string list
(** A header, a line per row between bars, then the cells with a field attribute, reverse or
    highlight. *)
