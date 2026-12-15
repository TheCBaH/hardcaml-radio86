(* The scenarios of the key injector on the machine (design 7.3), on the batched engine. *)
module S = Rk86_console_machine.Scenarios.Make (Rk86_engine_batched)
module LS = Rk86_console_machine.Loop_scenarios.Make (Rk86_engine_batched)
module SS = Rk86_console_machine.Stop_scenarios.Make (Rk86_engine_batched)
module DS = Rk86_console_machine.Debug_scenarios.Make (Rk86_engine_batched)
module RS = Rk86_console_machine.Retier_scenarios.Make (Rk86_engine_batched)

let measure () = S.measure ()
let replay () = RS.measure ()

let run ?only () =
  List.iter
    (fun (name, f) ->
      if only = None || only = Some name then begin
        let t0 = Unix.gettimeofday () in
        f ();
        Printf.printf "  (%s: %.1f s)\n%!" name (Unix.gettimeofday () -. t0)
      end)
    (S.all @ LS.all @ SS.fast @ DS.all @ RS.all)
