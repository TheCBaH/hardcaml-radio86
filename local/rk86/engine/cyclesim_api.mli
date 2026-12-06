(** The engine over any simulator with Hardcaml's Cyclesim interface. *)

module type Backend = sig
  val create :
    config:Hardcaml.Cyclesim.Config.t ->
    (Hardcaml.Signal.t Rk86.Top.Simulation.t -> Hardcaml.Signal.t Rk86.Top.O.t) ->
    ( Hardcaml.Bits.t ref Rk86.Top.Simulation.t,
      Hardcaml.Bits.t ref Rk86.Top.O.t )
    Hardcaml.Cyclesim.t
  (** The simulation build of the machine, as the backend makes a simulator of [f]. [config] asks
      for the RAM to be reachable by name. *)
end

module Make (_ : Backend) : Engine.S
