(** A complete frame reduced to one cell per character position (design 6). The CRTC blanks the edge
    lines of a tall cell and puts a cursor underline on one line, so each flag is reduced over the
    cell's scan lines: the interior ones decide blanking and reverse, any line lights an underline or
    a highlight. *)

type cell = {
  code : int option;  (** The character code of the cell. *)
  blank : bool;  (** [vsp] on every contributing line: the glyph is not shown. *)
  reverse : bool;
      (** [rvv] on most contributing lines; the effective one, with a block cursor in. *)
  underline : bool;  (** [lten] on any line. *)
  highlight : bool;  (** [hlgt] on any line. *)
}

type t = {
  rows : int;
  columns : int;
  cells : cell array;  (** Row by row. *)
  cursor : (int * int) option;
      (** Row and column of the first cell with [cursor] on some line. It only places the terminal's
          cursor; the reverse of a block cursor is already in {!cell.reverse}. *)
}

val of_frame : Rk86_observe.Raster.frame -> t option
(** [None] for a frame that is not [complete]. *)

val cell : t -> row:int -> column:int -> cell

val contributing : lines:int -> int list
(** The scan lines that decide blanking and reverse: [1 .. lines - 2] when [lines >= 3], else all. *)
