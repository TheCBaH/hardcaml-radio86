(* The reference engine: Hardcaml's own Cyclesim. *)
module S = Hardcaml.Cyclesim.With_interface (Rk86.Top.Simulation) (Rk86.Top.O)

include Cyclesim_api.Make (struct
  let create ~config f = S.create ~config f
end)
