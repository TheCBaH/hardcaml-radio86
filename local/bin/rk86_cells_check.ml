(* The frames a browser run recorded, against a native replay of the bundle it exported; or the last
   frame of a replay, for a run elsewhere to reach. *)
open Cmdliner
module Clock = Rk86_clock
module Cells = Rk86_console_core.Cells
module Cells_log = Rk86_web_core.Cells_log
module Raster = Rk86_observe.Raster

let engine_module = function
  | `Cyclesim -> Some (module Rk86_engine.Cyclesim_engine : Rk86_engine.Engine.S)
  | `Batched -> Batched.engine

let ( let* ) = Result.bind

(* each recorded frame, or why the replay has no frame equal to it *)
let check (module E : Rk86_engine.Engine.S) bundle recorded =
  let module D = Rk86_console_lib.Driver.Make (E) in
  let wanted = Hashtbl.create 1024 in
  List.iter (fun (cycle, _) -> Hashtbl.replace wanted (Clock.to_string cycle) None) recorded;
  let on_record : Rk86_observe.Analysis.record -> unit = function
    | Field f when Hashtbl.mem wanted (Clock.to_string f.cycle) ->
        Hashtbl.replace wanted (Clock.to_string f.cycle) (Cells.of_frame f)
    | _ -> ()
  in
  let* _ = D.replay ~on_record ~tier:Console bundle in
  List.fold_left
    (fun acc (cycle, cells) ->
      let* n = acc in
      let at = Clock.to_string cycle in
      match Hashtbl.find wanted at with
      | None -> Error ("no frame of the replay ends at " ^ at)
      | Some c when c <> cells -> Error ("the frame at " ^ at ^ " differs")
      | Some _ -> Ok (n + 1))
    (Ok 0) recorded

(* every complete frame of the replay that ended before [until] must be a recorded one, in order *)
let check_all (module E : Rk86_engine.Engine.S) bundle ~until recorded =
  let module D = Rk86_console_lib.Driver.Make (E) in
  let frames = ref [] in
  let on_record : Rk86_observe.Analysis.record -> unit = function
    | Field f when Clock.O.(f.cycle < until) ->
        Option.iter (fun c -> frames := (f.cycle, c) :: !frames) (Cells.of_frame f)
    | _ -> ()
  in
  let* end_, _, _ = D.replay ~on_record ~tier:Console bundle in
  if Clock.O.(end_ < until) then
    Error
      (Printf.sprintf "the session ends at %s, before %s" (Clock.to_string end_)
         (Clock.to_string until))
  else Cells_log.same ~expected:(List.rev !frames) recorded

(* the last complete frame of the replay, as a line of [Cells_log] *)
let last (module E : Rk86_engine.Engine.S) bundle =
  let module D = Rk86_console_lib.Driver.Make (E) in
  let frame = ref None in
  let on_record : Rk86_observe.Analysis.record -> unit = function
    | Field f -> Option.iter (fun c -> frame := Some (f.cycle, c)) (Cells.of_frame f)
    | _ -> ()
  in
  let* _ = D.replay ~on_record ~tier:Console bundle in
  match !frame with
  | Some (cycle, cells) -> Ok (Cells_log.line cycle cells)
  | None -> Error "the replay has no frame"

(* [frames] is the file to compare with, none for the last frame *)
let run out engine bundle frames until =
  let refuse m =
    prerr_endline ("rk86_cells_check: " ^ m);
    2
  in
  let environment =
    match engine with
    | `Cyclesim -> Ok ()
    | `Batched ->
        let private_tree = Rk86_live.Out_root.private_tree ?out () in
        Result.map ignore (Rk86_engine.Private.check_tmpdir ~private_tree)
  in
  let until_clock =
    match until with
    | None -> Ok None
    | Some _ when frames = None -> Error "--until needs --frames"
    | Some s -> (
        match Clock.of_string s with Some c -> Ok (Some c) | None -> Error ("not a clock: " ^ s))
  in
  match (engine_module engine, environment, until_clock) with
  | None, _, _ -> refuse "batched engine not built"
  | _, Error m, _ | _, _, Error m -> refuse m
  | Some engine, Ok (), Ok until -> (
      let replay f =
        match f () with
        | exception Rk86_engine.Private.Failed log ->
            prerr_endline (Rk86_engine.Private.failure_line log);
            1
        | Ok line ->
            print_endline line;
            0
        | Error m ->
            prerr_endline ("rk86_cells_check: " ^ m);
            1
      in
      match (Rk86_engine.Bundle.open_ bundle, frames) with
      | Error m, _ -> refuse m
      | Ok bundle, None -> replay (fun () -> last engine bundle)
      | Ok bundle, Some frames -> (
          match Cells_log.parse (In_channel.with_open_bin frames In_channel.input_all) with
          | Error m -> refuse m
          | Ok [] -> refuse "no frame is recorded"
          | Ok recorded -> (
              let equal = Result.map (Printf.sprintf "%d frames equal") in
              match until with
              | None -> replay (fun () -> equal (check engine bundle recorded))
              | Some until -> (
                  match List.find_opt (fun (c, _) -> Clock.O.(c >= until)) recorded with
                  | Some (c, _) ->
                      refuse
                        (Printf.sprintf "the frame at %s is not before %s" (Clock.to_string c)
                           (Clock.to_string until))
                  | None -> replay (fun () -> equal (check_all engine bundle ~until recorded))))))

let out =
  Arg.(
    value
    & opt (some string) None
    & info [ "out" ] ~docv:"DIR"
        ~doc:"The output root, else $(b,RK86_OUT), else the repository's out.")

let engine =
  Arg.(
    value
    & opt (enum [ ("cyclesim", `Cyclesim); ("batched", `Batched) ]) `Cyclesim
    & info [ "engine" ] ~docv:"ENGINE" ~doc:"$(b,cyclesim) or $(b,batched).")

let bundle =
  Arg.(
    required & opt (some file) None & info [ "bundle" ] ~docv:"DIR|TAR" ~doc:"The session bundle.")

let frames =
  Arg.(
    value
    & opt (some file) None
    & info [ "frames" ] ~docv:"FILE"
        ~doc:
          "The recorded frames, a line each as $(b,Cells_log) writes them. Without it the last \
           frame of the replay is printed.")

let until =
  Arg.(
    value
    & opt (some string) None
    & info [ "until" ] ~docv:"CLOCK"
        ~doc:
          "With $(b,--frames): they must be all the complete frames of the replay that ended \
           before this master clock, in order.")

let () =
  exit
    (Cmd.eval'
       (Cmd.v
          (Cmd.info "rk86_cells_check"
             ~doc:"Compare recorded frames with a native replay of their session.")
          Term.(const run $ out $ engine $ bundle $ frames $ until)))
