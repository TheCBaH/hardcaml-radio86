(** The frame on the terminal: the alternate screen's cells, drawn by diff against what is shown, with
    SGR for reverse, underline and highlight; blank cells are spaces. The last line of the terminal
    is the status line. A terminal smaller than the frame shows its top left corner, and the status
    line says so. *)

type t

val create : unit -> t
(** Nothing is shown yet: the first {!draw} is complete. *)

val forget : t -> t
(** After something else wrote on the terminal: the next {!draw} is complete. *)

val draw : t -> rows:int -> columns:int -> status:string -> Cells.t -> t * string
(** The bytes that bring a terminal of [rows] by [columns] to the cells and the status line, and the
    cursor to its place (hidden when the frame has none in view). Nothing changed, nothing written. *)

val area : rows:int -> columns:int -> Cells.t -> int * int
(** The rows and columns of the frame that a terminal of this size shows. *)
