(** The glyphs of the page's canvas: the cells of the RK86's font as the monitor's CRTC shows them,
    or Unicode characters where there is no font. *)

val width : int
(** Dots in a line of a cell. *)

val lines : int
(** Lines of a cell. *)

val underline : int
(** The line an underline lights. *)

type t =
  | Font of Bytes.t
      (** [lines] bytes a code for 128 codes, bit [width - 1] the leftmost dot and a 1 a lit one:
          no attribute applied. *)
  | Unicode of int array  (** A code point for each of the 128 codes. *)

val of_font : string -> (t, string) result
(** From the bytes of [sgr.bin], which must have the SHA-1 {!Rk86_spec.Rom_digests.font_sha1}. *)

val unicode : t
