(** Lockstep against Rivet's behavioural model of the 8080 (A9): the observed instructions are replayed
    one by one in the model, and the program counter, the fetched bytes, the ordered data accesses, the
    registers after the instruction and the T-state count are compared. The model gets the same program
    and the same start state; its memory is a parameter ({!Make}), by default {!Flat}. The first
    difference is reported with the T-states and the waveform times that contain it. *)

type setup = {
  memory : (int * string) list;
      (** Loaded into the model's memory before the run: (address, bytes). *)
  pc : int;  (** The address of the first instruction compared. *)
  sp : int;
  known : (int * string * string) list;
      (** Classified differences: (first opcode byte, kind, note). A difference of that kind in that
          instruction is recorded in {!report.classified} and does not stop the run. *)
  start_regs : Regs.t option;
      (** The registers of the model at [pc]; unset ones are zero, flags [02] (the harness's boot state). *)
}

type plant =
  | No_plant
  | Ult
  | Aux
  | Carry  (** Deliberate model bugs, to show that the check notices one. *)

type divergence = {
  idx : Rk86_clock.t option;  (** The observed instruction's index; [None]: of the capture. *)
  pc : int option;
  what : string;
      (** [pc], [bytes], [accesses], [access order], [reg <name>], [tstates], [capture], [unobserved] or
          one of the memory's own ({!MEMORY.verdict}). *)
  detail : string;
  first : Rk86_clock.t;
  last : Rk86_clock.t;  (** T-states of the observed instruction. *)
  time_first : int64 option;
  time_last : int64 option;  (** Waveform timestamps of those samples. *)
}

type report = {
  compared : int;  (** Instructions in agreement. *)
  skipped : int;  (** Observed before [pc]: the harness's boot preamble. *)
  partial : int;
      (** Compared without registers (the last instruction, whose successor never began). *)
  tail : int;  (** A last fetch the capture cut short, left out. *)
  halted : bool;  (** The model halted where the observation did. *)
  divergence : divergence option;  (** The first. *)
  model_tstates : int;
  waits : int;  (** READY waits of the instructions in agreement. *)
  held : int;  (** Their T-states in HOLD, as {!Make.run}'s [held] counted them. *)
  all : divergence list;  (** With [~all], every one found; otherwise just the first. *)
  classified : (divergence * string) list;  (** The known differences met, with their notes. *)
}

(** The memory the model runs on, with its ports. *)
module type MEMORY = sig
  include Rivet_compute.MEMORY with type value = int

  val poke : t -> int -> string -> unit
  (** Loads a segment of {!setup.memory}. *)

  val input : t -> int -> int
  (** The byte [IN] reads from a port. *)

  val output : t -> int -> int -> unit

  val start : t -> Instr.t -> unit
  (** The model is about to run the observed instruction. *)

  val verdict : t -> (unit, string * string) result
  (** The model ran it: a difference only the memory sees, as a divergence's [what] and [detail]. *)
end

module Flat : sig
  include MEMORY

  val create : unit -> t
  (** 64 KiB of zeroed RAM. [IN] reads the byte the bus delivered; [OUT] goes nowhere. *)
end

module Make (M : MEMORY) : sig
  val run :
    ?plant:plant ->
    ?all:bool ->
    ?held:(Instr.t -> model:int -> int) ->
    M.t ->
    setup ->
    time_of:(Rk86_clock.t -> int64 option) ->
    Instr.t list ->
    report
  (** [held] gives the T-states of an instruction the CPU stood in HOLD, apart from its waits; [model]
      is the model's count for it. None by default. *)

  val run_seq :
    ?plant:plant ->
    ?all:bool ->
    ?held:(Instr.t -> model:int -> int) ->
    M.t ->
    setup ->
    time_of:(Rk86_clock.t -> int64 option) ->
    Instr.t Seq.t ->
    report
  (** {!run} on instructions as they come: each is held until the next has come, to tell the last. *)
end

val run :
  ?plant:plant ->
  ?all:bool ->
  setup ->
  time_of:(Rk86_clock.t -> int64 option) ->
  Instr.t list ->
  report
(** On a fresh {!Flat}. *)

val plant_of_string : string -> plant option
val pp_divergence : Format.formatter -> divergence -> unit
