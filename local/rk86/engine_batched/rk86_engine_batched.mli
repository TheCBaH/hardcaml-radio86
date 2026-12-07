(** The engine that runs the emitted Verilog of the machine under Verilator in a shared library of
    its own, which steps, applies the actions, tags and encodes the samples in C++
    (local/verilog/rk86_samples_stub.cpp): one foreign call per batch. It builds in
    [TMPDIR/batched/build], with the compiler's output in the private log
    [<TMPDIR>/engine-batched.log], and keeps its library in [TMPDIR/batched/cache], by a hash of the
    Verilog, the stub and the commands. The RAM is read through the model's copy of it. *)

type options = { cache : bool  (** Whether to keep the library for the next run. *) }

val default : options

module Make (_ : sig
  val options : options
end) : Rk86_engine.Engine.S

include Rk86_engine.Engine.S
(** With {!default}. *)
