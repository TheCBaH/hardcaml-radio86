(** The engine over [hardcaml_c]. It builds in [TMPDIR], with the compiler's output in the private log
    [<TMPDIR>/engine-c.log]; the RAM cannot be read ({!Rk86_engine.Engine.S.ram} is [None]). *)

module Make (_ : sig
  val compiler_command : string
  (** The C compiler and its options, before the file arguments. *)
end) : Rk86_engine.Engine.S

include Rk86_engine.Engine.S
(** With [gcc -O2]. *)
