(** The bytes the DMA channel of the CRTC reads, grouped by the row buffer they go to: the field and
    row of the fill target that holds on each transfer's clock, not the row on screen. Row 0 of a
    field is fetched during the retrace of the one before it.

    {!compare} puts a raster frame beside the groups of its field, decoded as the 8275 reads them, in
    the attribute mode the CPU's writes to the CRTC select. A blank row without its bytes is
    explained, not a mismatch. *)

type row = {
  field : int option;
  row : int option;
  first : Rk86_clock.t;
      (** The master cycles of the first and last byte; both of the fill's without one. *)
  last : Rk86_clock.t;
  bytes : int option list;  (** In the order read. *)
  underrun : bool;
}

type decoded = {
  codes : int option array;  (** What the row shows, by column: [None] where no byte says. *)
  controls : (int * int) list;  (** The field attributes and end codes, as (column, byte). *)
  screen_end : bool;  (** An end of screen code: the rows below are blank. *)
}

val decode : columns:int -> visible:bool -> int option Seq.t -> decoded * int option Seq.t
(** A row from the bytes fetched for it and after it, and what is left. [visible]: a field attribute
    takes a blank position; without, it is followed by the byte shown at its position. A stop DMA code
    is read as its end code: the bytes the controller then leaves unfetched are not known here. *)

type why =
  | Underrun  (** This row or one above it began without its bytes. *)
  | Screen_ended  (** By a code above. *)
  | Not_fed  (** No fill was started for it. *)
  | Display_off

type report = {
  field : int option;
  cycle : Rk86_clock.t;  (** The frame's. *)
  rows : int;
  matched : int;  (** Rows that show what was fed. *)
  controls : (int * (int * int) list) list;  (** Of the matched rows that hold codes. *)
  explained : (int * why) list;  (** Blank rows without their bytes. *)
  mismatched : (int * int list) list;  (** A row and the columns that differ. *)
}

val why_name : why -> string

type t

val init : t

val resume : t -> t
(** A new feed for a capture that goes on where [t] is, without the transfers [t] saw: the DACK is
    unknown until a {!Events.Dma}, and the CRTC's attribute mode until the CPU programs it. *)

val covers : t -> Raster.frame -> bool
(** Whether the feed saw the whole fill of the frame's field, for {!compare}'s report to mean
    something: not so for the fields up to the one being filled at {!resume}. *)

val step : t -> Events.t -> t * row list
(** A group, when the fill moves on. *)

val finish : t -> t * row list

val settled : t -> bool
(** No commit is held for an event of a later clock. *)

val visible : t -> bool
(** The attribute mode the CPU last programmed; transparent before it does. *)

val compare : t -> Raster.frame -> t * report
(** Once, after the events up to the frame's strobe; the groups of its field and of those before are
    forgotten. *)
