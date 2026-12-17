(** The engine that runs the emitted Verilog of the machine under Verilator in a shared library of
    its own, which steps, applies the actions, tags and encodes the samples in C++
    (local/verilog/rk86_samples_stub.cpp): one foreign call per batch. It builds in
    [TMPDIR/batched/build], with the compiler's output in the private log
    [<TMPDIR>/engine-batched.log], and keeps its library in [TMPDIR/batched/cache], by a hash of the
    Verilog, the stub and the commands. The RAM is read through the model's copy of it. *)

module Abi : sig
  (** The C ABI of the library, for the call scripts. *)

  open Ctypes

  type t = {
    roles : unit -> string;
    create : int -> int ptr -> int -> Unsigned.uint16 ptr -> int -> char ptr -> unit ptr;
    stage : unit ptr -> char ptr -> string -> int;
    action : unit ptr -> int64 -> int -> int64 -> int64 -> int;
    run : unit ptr -> int64 -> int -> int64;
    stop_hits : unit ptr -> int;
    break : unit ptr -> int -> int -> int;
    batch : unit ptr -> char ptr;
    cycle : unit ptr -> int64;
    ram : unit ptr -> int -> int;
    rom : unit ptr -> int -> int;
    shadowed : unit ptr -> int;
    close : unit ptr -> unit;
    set_cycle : (unit ptr -> int64 -> int) option;  (** of a test build *)
  }

  val load : cache:bool -> test:bool -> t
  (** Builds the library, or takes the kept one, and binds it. The compiler's output is on stdout
      and stderr. *)
end

type options = {
  cache : bool;  (** Whether to keep the library for the next run. *)
  test : bool;  (** A library with [rk86_test_set_cycle], for {!Make.seed}. *)
}

val default : options

module Make (_ : sig
  val options : options
end) : sig
  include Rk86_engine.Engine.S

  val seed : t -> Rk86_clock.t -> unit
  (** Moves the engine to a later clock without stepping the machine; the next batch carries the
      jump. Raises [Invalid_argument] inside a RESET window, for a clock that has passed or without
      a test build. *)
end

include Rk86_engine.Engine.S
(** With {!default}. *)
