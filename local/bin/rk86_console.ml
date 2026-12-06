open Cmdliner
module Out_root = Rk86_live.Out_root
module Private = Rk86_engine.Private

type engine = Cyclesim | C | Verilator | Batched

let engines = [ ("cyclesim", Cyclesim); ("c", C); ("verilator", Verilator); ("batched", Batched) ]
let native = function Cyclesim -> false | C | Verilator | Batched -> true

let out =
  Arg.(
    value
    & opt (some string) None
    & info [ "out" ] ~docv:"DIR"
        ~doc:"The output root, else $(b,RK86_OUT), else the repository's out.")

let engine =
  Arg.(
    value
    & opt (enum engines) Cyclesim
    & info [ "engine" ] ~docv:"ENGINE" ~doc:"The engine: $(b,cyclesim), $(b,c) or $(b,verilator).")

let check_env =
  Arg.(
    value & flag
    & info [ "check-env" ] ~doc:"Check the environment the engine needs, and exit before it starts.")

let print_out_root =
  Arg.(
    value & flag
    & info [ "print-out-root" ] ~doc:"Print the absolute output root and exit; for the launcher.")

(* Core reads TMPDIR when it starts, so a native backend can only be refused, never redirected *)
let environment ~out engine =
  if native engine then
    Result.map ignore (Private.check_tmpdir ~private_tree:(Out_root.private_tree ?out ()))
  else Ok ()

let run out engine check_env print_out_root =
  if print_out_root then begin
    print_endline (Out_root.resolve ?out ());
    0
  end
  else
    match environment ~out engine with
    | Error m ->
        prerr_endline m;
        2
    | Ok () ->
        if check_env then begin
          print_endline "rk86_console: environment ok";
          0
        end
        else begin
          prerr_endline "rk86_console: no interactive mode yet";
          2
        end

let () =
  exit
    (Cmd.eval'
       (Cmd.v
          (Cmd.info "rk86_console" ~doc:"The Radio-86RK in a terminal.")
          Term.(const run $ out $ engine $ check_env $ print_out_root)))
