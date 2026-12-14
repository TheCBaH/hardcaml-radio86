(** The video RAM the monitor displays, 76d0-7ff3: 30 rows of 78 bytes. Its view starts from the RAM
    image of the run, or a snapshot taken as the capture starts, and follows the write commits, each
    at its own master cycle, whatever the screen has fetched by then. RESET does not change it.
    Without an image a byte is unknown until written. *)

val base : int
val columns : int
val rows : int

type write = {
  cycle : Rk86_clock.t;
  epoch : int;
  addr : int;
  row : int;
  column : int;
  data : int option;
  owner : Commits.owner option;
}

type t

val init : ?ram:string -> unit -> t
(** [ram] is the image from 0000, at most 64 KiB. *)

val step : t -> Events.t -> t * write list
val byte : t -> row:int -> column:int -> int option

val written : t -> row:int -> column:int -> Rk86_clock.t option
(** The master cycle of the last write to it; [None] while it is as the image left it. *)

val row : t -> int -> int option array
(** Its bytes. *)

val differences : t -> visible:bool -> Raster.frame -> (int * int list) list
(** The rows and columns where the frame does not show this memory, read as the CRTC does from
    {!base} on: for a settled screen without stop DMA codes. *)

val text : t -> string list
(** A line per row, as the glyphs of its bytes. *)
