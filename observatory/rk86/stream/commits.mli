(** The commit stream: the strobed record of completed transfers and RESET, read on every master
    clock, so a one-clock event between two CPU samples is not lost. The CPU strobes (DBIN, WR) say
    which transfer is pending; RESET discards it and starts a new epoch. A commit is a completed
    transfer even on a RESET sample: the producer's strobe is the claim. *)

type owner = Cpu | Dma

type sample = {
  cycle : Rk86_clock.t;  (** The master cycle: 0 at the first sample of the capture. *)
  reset : bool option;
  a : int option;  (** The CPU's address pins. *)
  dbin : bool option;
  wr_n : bool option;
  commit : bool option;
  write : bool option;
  addr : int option;
  data : int option;
  owner : owner option;
}

type commit = {
  cycle : Rk86_clock.t;
  epoch : int;
  write : bool option;
  addr : int option;
  data : int option;
  owner : owner option;
}

type reset = {
  cycle : Rk86_clock.t;
  epoch : int;
      (** The epoch that starts. A reset at the first sample is the capture's own and starts epoch
          0. *)
}

type discarded = {
  cycle : Rk86_clock.t;
  epoch : int;
  since : Rk86_clock.t;  (** The master cycle its strobe was first seen. *)
  write : bool;
  addr : int option;
  why : string;
}
(** A CPU transfer that did not commit. *)

type note = { cycle : Rk86_clock.t; msg : string }
type out = Commit of commit | Reset of reset | Discarded of discarded | Note of note
type t

val init : t

val resume : t -> t
(** The state for a capture that goes on from [t] without the samples in between: its clock, epoch
    and RESET level. A CPU strobe active at the next sample is taken as committed already. *)

val epoch : t -> int

val idle : t -> bool
(** A sample was seen, without RESET, and no strobe is active: another such sample without a commit
    gives nothing and changes nothing but the time. *)

val step : t -> sample -> t * out list

val finish : last:Rk86_clock.t -> t -> out list
(** End of the capture: a pending transfer is discarded, at the cycle [last] of the last clock run,
    which a sparse stream may not have sampled. *)

val cycle : out -> Rk86_clock.t
val owner_name : owner -> string

(** A byte image: a baseline and the write commits since. RESET does not change it. *)
module Mem_fold : sig
  type t

  val create : ?size:int -> ?baseline:string -> unit -> t
  (** Addresses from 0 below [size] (default 65536); commits outside are ignored. *)

  val step : t -> out -> t

  val byte : t -> int -> int option
  (** [None]: neither the baseline nor a write says; after a write to an unknown address, no byte
      that was not written since is known. *)
end
