(** The keyboard as the monitor scans it. The monitor selects scan lines on port A of PPI 1 (a 0 bit
    selects), reads the rows on port B (a 0 bit is a key down on a selected line) and the three
    modifiers on port C, bits 5 to 7 (0 is down). A key is seen down by a read of its line, and up by
    a later read of it that shows the row high; when more than one line is selected only a read that
    shows every row high says anything, that nothing selected is down. *)

val matrix : string array array
(** By scan line, then row: the names of the keys. *)

val modifiers : string array
(** From bit 5 of port C. *)

type out =
  | Down of { cycle : Rk86_clock.t; key : string }
  | Up of { cycle : Rk86_clock.t; key : string; since : Rk86_clock.t; reads : int }
      (** [since] is the cycle it was first seen down, [reads] the reads that found it so. *)
  | Scans of {
      first : Rk86_clock.t;
      last : Rk86_clock.t;  (** The first and last read of port B. *)
      reads : int;  (** Of port B. *)
      single : int;  (** Of them, with one line selected. *)
      held : string list;  (** Seen down and not up at the end. *)
    }

type t

val init : t
val step : t -> Events.t -> t * out list

val finish : t -> t * out list
(** The {!Scans} of the capture, once, if port B was read. *)
