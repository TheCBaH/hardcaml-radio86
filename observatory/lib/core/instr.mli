(** The instruction model: instruction spans from the bus, decoded with Rivet's i8080 decoder, and the
    register snapshots around them. An instruction starts at its opcode fetch and ends where the next one
    starts (or at the halt acknowledge); its [after] registers are read at the point the manifest names, so
    never in the middle of the next fetch's work. *)

type t = {
  idx : Rk86_clock.t;
  epoch : int;
  pc : int option;  (** The address of the opcode fetch. *)
  bytes : int list;  (** The opcode and operand bytes as fetched. *)
  expected_len : int option;  (** From Rivet's descriptor table. *)
  text : string option;  (** Rivet's canonical text; [None] when the bytes are incomplete. *)
  first : Rk86_clock.t;
  last : Rk86_clock.t;
      (** The T-state before the next instruction's [T1] (internal T-states included), or the first [WAIT]
          sample for [HLT]; the last transfer's T-state when no next instruction began. *)
  tstates : int;
  accesses : Bus.cycle list;  (** Every accepted transfer, in bus order. *)
  before : Regs.t option;
  after : Regs.t option;
  complete : bool;
  why : string;  (** Why it is not complete. *)
}

type out =
  | Instruction of t
  | Halt_evidence of {
      first : Rk86_clock.t;
      samples : (Rk86_clock.t * int option * int option) list;
    }
      (** The samples around the halt cycle (the five before it, which include the [HLT] fetch, and the cycle
          itself): T-state, [A] pin and the internal [PC]. Evidence only. *)
  | Note of { at : Rk86_clock.t; msg : string }

type snapshot = {
  regs : Regs.t;
      (** As [before] of the instruction whose fetch was accepted: [pc] is the fetch address. *)
  pc : int;  (** The latched fetch address. *)
  raw_pc : int option;  (** The sampled PC: [pc + 1] for a fetch. *)
  at : Rk86_clock.t;  (** The T-state that accepted the fetch. *)
  epoch : int;
}

type state

val init : ?idx:Rk86_clock.t -> Snapshot.t -> state
val step : state -> Frame.t -> Bus.out list -> state * out list

val snapshot : state -> snapshot option
(** The registers at the last accepted fetch (rule [Fetch_accepted]); none before the first one and after
    a RESET. *)

val finish : state -> Bus.out list -> out list
(** End of the capture, with what {!Bus.finish} reports. *)

val describe : int list -> origin:int -> int option * string option
(** The length Rivet's table gives for the opcode and the canonical text of a complete byte string. *)
