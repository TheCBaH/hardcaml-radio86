(* A live session of the console's loop, exported as the browser does: its bundle as an archive and
   the frames it showed. *)
module Clock = Rk86_clock
module Cells = Rk86_console_core.Cells
module Cells_log = Rk86_web_core.Cells_log
module Loop = Rk86_console_core.Loop.Make (Rk86_engine.Cyclesim_engine)

let () =
  let loop = Loop.create ~adaptive:false ~now_ms:(fun () -> 0.) () in
  let frames = ref [] in
  Loop.request loop (Policy Game);
  Loop.request loop (Press (Rk86_console_core.Inject.key "D"));
  Loop.script loop ~at:(Clock.of_int 400_000) (Request Reset);
  while Clock.O.(Loop.cycle loop < Clock.of_int 900_000) do
    List.iter
      (function
        | Rk86_stream.Analysis.Field f ->
            Option.iter (fun c -> frames := Cells_log.line f.cycle c :: !frames) (Cells.of_frame f)
        | _ -> ())
      (Loop.round loop).records
  done;
  let write name text = Out_channel.with_open_bin name (fun oc -> output_string oc text) in
  let bundle =
    Result.get_ok (Rk86_session.Bundle.make (Loop.session loop) ~images:(Loop.images loop))
  in
  write "session.tar" (Rk86_web_core.Tar.write (Rk86_session.Bundle.entries bundle));
  write "frames.txt" (String.concat "" (List.rev_map (fun l -> l ^ "\n") !frames));
  Printf.printf "%d frames\n" (List.length !frames);
  List.iter
    (fun (l : Rk86_session.Session.line) ->
      match l.action with
      | Keys _ -> print_endline ("keys at " ^ Clock.to_string l.cycle)
      | Reset -> print_endline ("reset at " ^ Clock.to_string l.cycle)
      | _ -> ())
    (Loop.lines loop);
  Loop.close loop
