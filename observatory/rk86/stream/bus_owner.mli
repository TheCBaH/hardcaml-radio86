(** Who has the bus. The 8257 holds the CPU (HLDA) for a burst of reads of the video RAM, and the
    CRTC fills a row buffer from it. This gives each row the master clocks the CPU was held for
    while the row's buffer was the fill target, the bursts that began, the bytes the DMA read and the
    transfers of the CPU, and checks that the two never share a clock: a commit of the CPU while
    HLDA is high, or of the DMA while it is low, is a [Violation]. *)

type row = {
  field : int option;
  row : int option;  (** The fill target: the row being filled and its field. *)
  first : int;  (** The master cycle the target was set. *)
  last : int;  (** And the one that replaced it. *)
  owned : int;  (** Master clocks of HLDA high between the two. *)
  bursts : int;  (** Rises of HLDA. *)
  bytes : int;  (** Commits of the DMA. *)
  cpu : int;  (** Commits of the CPU. *)
}

type field = {
  field : int option;
  first : int;
  last : int;
  rows : int;
  owned : int;
  bursts : int;
  bytes : int;
  cpu : int;
}
(** The rows of one field's fill, when the target moves on to another field. *)

type violation = { cycle : int; what : string }
type out = Row of row | Field of field | Violation of violation
type t

val init : t
val step : t -> Events.t -> t * out list

val finish : t -> t * out list
(** The row and the field still open at the end of the capture are not reported. *)
