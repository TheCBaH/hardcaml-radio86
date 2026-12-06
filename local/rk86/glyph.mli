(** A character cell as the 8275 and the RK86's video circuit show it: the reference for the dot path in
    RTL and for reading screens. *)

val width : int
(** Dots in a line of a cell. *)

val render :
  ?cursor:bool ->
  ?lten:bool ->
  ?vsp:bool ->
  ?rvv:bool ->
  params:int * int * int * int ->
  int ->
  int array
(** [render ~params code] is the cell of [code] (0 to 127), one element per scan line, bit [width - 1]
    the leftmost dot and a 1 a lit one. [params] are the four bytes of the CRTC's Reset command, which
    give the number of lines, the underline line, the line counter mode and the cursor format. An
    underline line above 7 blanks the first and the last line.

    [vsp] blanks the cell, [lten] lights its underline line (over [vsp]) and [rvv] inverts it (after
    both). [cursor] says that the cursor shows here, as an underline or a reversed block by the
    format; its blinking is the caller's. *)

val classes : params:int * int * int * int -> int array
(** For each code, the lowest code whose {!render} (without cursor or attributes) is the same: the
    class of the glyphs that look alike. *)
