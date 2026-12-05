(** The events of an RK observation, each at a master cycle: those of the i8080 models over the CPU
    frames, the commit stream, the strobes of PPI 1 and the DMA handshake. JSON lines and text are
    deterministic functions of the events. *)

type ppi = {
  cycle : int;
  write : bool;
  port : int option;  (** A1:A0 of the transfer: ports A, B and C, or the control register. *)
  data : int option;  (** The byte written, or accepted by the read. *)
  pa : int option;  (** The pins in the strobe's master clock: before a write takes effect. *)
  pb : int option;
  pc : int option;
}
(** A committed CPU access to PPI 1. *)

type dma = {
  cycle : int;
  hrq : bool option;
  hlda : bool option;
  dack : int option;  (** A bit for each channel. *)
  tc : bool option;
}
(** The DMA handshake from a master clock where it changes. The transfers are commits of the owner
    DMA, whose DACK and TC are those that hold on their clock. *)

type t =
  | Cpu of { first : int option; cycle : int; ev : I8080_trace.Events.t }
      (** [cycle] is the master cycle of the T-state the event ends at (or of the one it names),
          [first] that of the first T-state of a span. The T-state numbers inside [ev] count CPU
          samples. *)
  | Bus of Commits.out
  | Ppi of ppi
  | Dma of dma

val header : Profile.binding -> string
(** The first line of a JSONL stream: format, binding and profile. *)

val cycle : t -> int

val to_json : t -> string option
(** One object on one line, its kind in ["ev"]; a CPU event is the i8080 object with its master
    cycles after ["ev"]. [None] for the events that are only inputs of other models. *)

val to_text : t -> string option
