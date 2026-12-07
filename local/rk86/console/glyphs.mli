(** The character of an RK86 code in a terminal cell: {!Rk86_observe.Raster.glyph}, ASCII up to [5F]
    then the Cyrillic capitals, with the pseudographic codes [01]-[1F] drawn as block, box and arrow
    characters, or a space where the font's glyph is empty. *)

val of_code : int option -> string
(** One terminal column. *)
