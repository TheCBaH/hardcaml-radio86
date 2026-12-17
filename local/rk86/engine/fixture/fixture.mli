(** A synthetic image with bytes of our own, and the session that loads it into a running machine
    and starts it from the monitor. *)

val key : string -> int64
(** The bit of the named key in the matrix inputs. *)

val marker : string

val marker_addr : int
(** The program stores the 8 characters of [marker] at [marker_addr], in the video RAM (row 12, column
    30), and loops. *)

val program : string
val program_sha : string

val tape : string
(** A tape file of {!program} at 0000, with its trailer. *)

val tape_image : string
(** The 32 KiB image of {!tape}, known to {!images}. *)

val register : string -> string
(** Makes an image known to {!images}, and gives it back. *)

val all_images : unit -> string list
(** Every registered image. *)

val images : sha256:string -> string
(** The registered image of a digest; [program] is. Raises [Invalid_argument] for any other. *)

val header_of : initial:string -> string -> Rk86_engine.Session.header

val fold_decode :
  Rk86_engine.Decode.t -> (string -> Rk86_observe.Events.t list) * (unit -> Rk86_engine.Decode.out)
(** The batches fed to the decoder, each giving its events, and, at the end, everything it made. *)

type fetch = {
  first : Rk86_clock.t;  (** The clock of T1, where SYNC is high. *)
  accepted : Rk86_clock.t;  (** The clock the decoder accepts the opcode at. *)
  addr : int;
}

val fetches : Rk86_observe.Events.t list -> fetch list
(** The opcode fetches a decode completed, in order. *)

type recorded = {
  session : Rk86_engine.Session.t;  (** The load, the keys typed and the stop. *)
  batches : string list;
  decoded : Rk86_engine.Decode.out;
  before : string;  (** The 8 bytes at {!marker_addr} when the monitor first waits for a key. *)
  after : string;  (** And at the end. *)
  ready : int;  (** The clock of that first wait. *)
}

val record :
  (module Rk86_engine.Engine.S) -> tier:Rk86_observe.Samples.tier -> load_at:int -> recorded
(** Runs the engine to [load_at], loads {!program} there, types G and Return as the monitor takes them
    (a key goes down at each wait for a key and up when the monitor has it) and runs 200,000 clocks
    more, decoding as it goes. *)
