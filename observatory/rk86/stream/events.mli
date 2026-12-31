(** The events of an RK observation, each at a master cycle: those of the i8080 models over the CPU
    frames, the commit stream, the strobes of PPI 1, the DMA handshake and the CRTC. Their text is a
    deterministic function of the events. *)

type ppi = {
  cycle : Rk86_clock.t;
  write : bool;
  port : int option;  (** A1:A0 of the transfer: ports A, B and C, or the control register. *)
  data : int option;  (** The byte written, or accepted by the read. *)
  pa : int option;  (** The pins in the strobe's master clock: before a write takes effect. *)
  pb : int option;
  pc : int option;
}
(** A committed CPU access to PPI 1. *)

type dma = {
  cycle : Rk86_clock.t;
  drq : bool option;  (** The CRTC's request. *)
  hrq : bool option;
  hlda : bool option;
  dack : int option;  (** A bit for each channel. *)
  tc : bool option;
}
(** The DMA handshake from a master clock where it changes. The transfers are commits of the owner
    DMA, whose DACK and TC are those that hold on their clock. *)

type scan = {
  cycle : Rk86_clock.t;
  field : int option;  (** Counted from RESET; a field begins with its first displayed row. *)
  row : int option;
  line : int option;  (** Of the row. *)
  column : int option;
  char : int option;
  attr : int option;  (** The field attribute in effect: U R GG B H from bit 5. *)
  vsp : bool option;
  lten : bool option;
  rvv : bool option;
  hlgt : bool option;
  cursor : bool option;
}
(** A displayed position as the CRTC shows it, on the character clock that leaves it: every position
    of every line of a field. *)

type fill = { cycle : Rk86_clock.t; buf : int option; field : int option; row : int option }
(** The row buffer the CRTC fills, and the field and row it fills it for. *)

type crtc =
  | Scan of scan
  | Fill of fill
      (** From a master clock where the target changes. A transfer of the DMA goes to the target
          that holds on its clock. *)
  | Frame of { cycle : Rk86_clock.t; field : int option }  (** [field] ends. *)
  | Underrun of fill  (** The row of the target begins without all its bytes. *)

type t =
  | Cpu of { first : Rk86_clock.t option; cycle : Rk86_clock.t; ev : I8080_core.Events.t }
      (** [cycle] is the master cycle of the T-state the event ends at (or of the one it names),
          [first] that of the first T-state of a span. The T-state numbers inside [ev] count CPU
          samples. *)
  | Bus of Commits.out
  | Ppi of ppi
  | Dma of dma
  | Crtc of crtc
  | Fetch of { cycle : Rk86_clock.t; addr : int }
      (** The CPU fetches the instruction at [addr], an address of the watch set: the T-state of its
          first machine cycle ends at [cycle], without the instruction pipeline. *)
  | Reset_release of { cycle : Rk86_clock.t }
      (** RESET falls at [cycle]: the first master clock without it. Only an observation given a
          watch set reports it. *)
  | Unsupported of { cycle : Rk86_clock.t; devices : int }
      (** An access that no model here stands for, on each master clock with its strobe: a bit for
          each device, {!device_names}. *)
  | Action of { cycle : Rk86_clock.t; marker : Samples.marker }
      (** A session action of a sample stream, at its place in cycle order. It has no JSON. *)

val cycle : t -> Rk86_clock.t
val to_text : t -> string option
val crtc_cycle : crtc -> Rk86_clock.t

val device_names : int -> string list
(** ["bus"], ["crtc"], ["ppi"] and ["dma"] for bits 0 to 3. *)

val port_name : int -> string
(** ["a"], ["b"], ["c"] or ["control"]. *)
