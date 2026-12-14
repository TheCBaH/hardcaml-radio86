(** The models of the machine over one observation: a fold over the profile's events that gives each
    model's records. *)

type record =
  | Field of Raster.frame
  | Dma_row of Dma_feed.row
  | Field_check of Dma_feed.report  (** After its {!Field}, when the field is complete. *)
  | Vram_write of Vram.write
  | Monitor of Monitor.out
  | Keyboard of Keyboard_model.out
  | Bus_owner of Bus_owner.out

type t

val init : ?ram:string -> unit -> t
(** [ram] is the image from 0000 the run started from; without it a byte is unknown until written. *)

val step : t -> Events.t -> t * record list

val rebase : t -> ram:string -> t
(** [t] with its video RAM and monitor models started afresh from [ram], the image a load put in the
    RAM under RESET, outside the observed bus. The raster, the DMA feed, the keyboard and the bus
    owner carry on, and so does the session clock. *)

val finish : t -> t * record list
val vram : t -> Vram.t
val monitor : t -> Monitor.t

val dma_feed : t -> Dma_feed.t
(** For {!Vram.differences}, which needs its attribute mode. *)

val records : ?ram:string -> Events.t Seq.t -> record Seq.t
(** The records of the events as they are pulled, {!finish}'s last. *)
