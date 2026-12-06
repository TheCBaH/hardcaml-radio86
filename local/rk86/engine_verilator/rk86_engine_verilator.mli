(** The engine over [hardcaml_verilator]. It builds in [TMPDIR/verilator/build], with the compiler's
    output in the private log [<TMPDIR>/engine-verilator.log], and keeps its libraries in
    [TMPDIR/verilator/cache], by a hash of the circuit. The RAM is read through the backend's copy of
    it. *)

type options = {
  verilator_config : Hardcaml_verilator.Config.t;
  cache : bool;  (** Whether to keep the compiled library for the next run. *)
}

val default : options
(** Verilator 5, its commands shown (so that their output goes to the log), the cache on. *)

module Make (_ : sig
  val options : options
end) : Rk86_engine.Engine.S

include Rk86_engine.Engine.S
(** With {!default}. *)
