open Cmdliner
module Out_root = Rk86_live.Out_root
module Private = Rk86_engine.Private
module Samples = Rk86_observe.Samples

type engine = Cyclesim | C | Verilator | Batched

let built =
  [ ("cyclesim", Cyclesim); ("c", C); ("verilator", Verilator) ]
  @ if Batched.engine = None then [] else [ ("batched", Batched) ]

let name_of engine = fst (List.find (fun (_, e) -> e = engine) (("batched", Batched) :: built))
let native = function Cyclesim -> false | C | Verilator | Batched -> true

let engine_module : engine -> (module Rk86_engine.Engine.S) option = function
  | Cyclesim -> Some (module Rk86_engine.Cyclesim_engine)
  | C -> Some (module Rk86_engine_c)
  | Verilator -> Some (module Rk86_engine_verilator)
  | Batched -> Batched.engine

let out =
  Arg.(
    value
    & opt (some string) None
    & info [ "out" ] ~docv:"DIR"
        ~doc:"The output root, else $(b,RK86_OUT), else the repository's out.")

let engine =
  let names = String.concat ", " (List.map fst built) in
  Arg.(
    value
    & opt (enum (("batched", Batched) :: built)) Cyclesim
    & info [ "engine" ] ~docv:"ENGINE" ~doc:(Printf.sprintf "The engine: one of %s." names))

let check_env =
  Arg.(
    value & flag
    & info [ "check-env" ] ~doc:"Check the environment the engine needs, and exit before it starts.")

let print_out_root =
  Arg.(
    value & flag
    & info [ "print-out-root" ] ~doc:"Print the absolute output root and exit; for the launcher.")

let refuse message =
  prerr_endline message;
  2

(* Core reads TMPDIR when it starts, so a native backend can only be refused, never redirected *)
let environment ~out engine =
  match engine_module engine with
  | None -> Error "batched engine not built"
  | Some _ when native engine ->
      Result.map ignore (Private.check_tmpdir ~private_tree:(Out_root.private_tree ?out ()))
  | Some _ -> Ok ()

(* the options every command has: the launcher asks them of any command line *)
let guarded ~out ~engine ~check_env ~print_out_root f =
  if print_out_root then begin
    print_endline (Out_root.resolve ?out ());
    0
  end
  else
    match environment ~out engine with
    | Error m -> refuse m
    | Ok () ->
        if check_env then begin
          print_endline "rk86_console: environment ok";
          0
        end
        else f ()

let console out engine check_env print_out_root =
  guarded ~out ~engine ~check_env ~print_out_root (fun () ->
      refuse "rk86_console: no interactive mode yet")

let tier =
  Arg.(
    value
    & opt (enum [ ("full", Samples.Full); ("console", Samples.Console) ]) Samples.Console
    & info [ "tier" ] ~docv:"TIER" ~doc:"The sample tier: $(b,full) or $(b,console).")

let clocks =
  Arg.(
    value & opt int 16_000_000 & info [ "clocks" ] ~docv:"N" ~doc:"Master clocks to run from RESET.")

let bench out engine tier clocks check_env print_out_root =
  guarded ~out ~engine ~check_env ~print_out_root (fun () ->
      let (module E : Rk86_engine.Engine.S) = Option.get (engine_module engine) in
      match Rk86_engine.Bench.run (module E) ~tier ~clocks with
      | exception Private.Failed log ->
          prerr_endline (Private.failure_line log);
          1
      | result -> (
          let engine_clocks, clocks_s, records_s = Rk86_engine.Bench.rates result in
          Printf.printf
            "%s %s: %d clocks, %.0f clocks/s of the engine, %.0f with decoding, %.0f records/s\n"
            (name_of engine)
            (Rk86_engine.Bench.tier_name tier)
            result.clocks engine_clocks clocks_s records_s;
          let summary = Rk86_engine.Bench.summary ~engine:(name_of engine) ~tier result in
          match Rk86_summary.write ~out:(Out_root.resolve ?out ()) summary with
          | Ok () -> 0
          | Error m -> refuse ("rk86_console: " ^ m)))

let bench_cmd =
  Cmd.v
    (Cmd.info "bench" ~doc:"The throughput of an engine from RESET, with its summary.")
    Term.(const bench $ out $ engine $ tier $ clocks $ check_env $ print_out_root)

let () =
  exit
    (Cmd.eval'
       (Cmd.group
          ~default:Term.(const console $ out $ engine $ check_env $ print_out_root)
          (Cmd.info "rk86_console" ~doc:"The Radio-86RK in a terminal.")
          [ bench_cmd ]))
