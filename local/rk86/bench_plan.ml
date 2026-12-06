(* What the Verilator bench of long runs (local/verilog/rk86_frames_main.cpp) takes of a case: its
   RAM image and its key script as lines "<n> <keys> <modifiers>", in hex but for [n]: from CPU clock
   [n] after the monitor's first wait for a key, until the next line, those keys are down. *)

let keys (c : Case.t) =
  let presses = Case.presses c ~after:0 in
  if
    List.exists
      (fun (p : Case.press) -> match p.up with After_stamp _ -> true | At _ -> false)
      presses
  then Error "a key held until a stamp needs a run that sees the stamp"
  else
    Result.map
      (fun script ->
        let run = Keyboard.Script.start script in
        let times =
          List.sort_uniq compare
            (List.concat_map
               (fun (p : Case.press) ->
                 p.down :: (match p.up with At up -> [ up ] | After_stamp _ -> []))
               presses)
        in
        String.concat ""
          (List.map
             (fun n ->
               let held = Keyboard.Script.held run ~n in
               Printf.sprintf "%d %s %s\n" n (Sim.hex held.keys) (Sim.hex held.modifiers))
             times))
      (Keyboard.Script.parse (Case.script presses))
