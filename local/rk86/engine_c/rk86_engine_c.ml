module Private = Rk86_engine.Private
module S = Hardcaml_c.Cyclesim.With_interface (Rk86.Top.Simulation) (Rk86.Top.O)

module Make (O : sig
  val compiler_command : string
end) =
Rk86_engine.Cyclesim_api.Make (struct
  (* the RAM is a traced internal port of the other backends: this one cannot read it *)
  let create ~config:_ f =
    Private.with_captured_output ~log:(Private.log "engine-c") (fun () ->
        S.create ~compiler_command:O.compiler_command f)
end)

include Make (struct
  let compiler_command = "gcc -O2"
end)
