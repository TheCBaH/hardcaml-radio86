module Private = Rk86_engine.Private
module V = Hardcaml_verilator
module S = V.With_interface (Rk86.Top.Simulation) (Rk86.Top.O)

type options = { verilator_config : V.Config.t; cache : bool }

let default =
  {
    verilator_config = { V.Config.default with verilator_version = V5; verbose = true };
    cache = true;
  }

let rec mkdir_p dir =
  if not (Sys.file_exists dir) then begin
    mkdir_p (Filename.dirname dir);
    Sys.mkdir dir 0o700
  end

let remove_tree dir = ignore (Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote dir)))

module Make (O : sig
  val options : options
end) =
Rk86_engine.Cyclesim_api.Make (struct
  let create ~config f =
    let root = Filename.concat (Sys.getenv "TMPDIR") "verilator" in
    let builds = Filename.concat root "build" and cache_dir = Filename.concat root "cache" in
    mkdir_p builds;
    let build_dir = Filename.temp_dir ~temp_dir:builds "b" "" in
    let cache = if O.options.cache then V.Cache.Hashed { cache_dir } else No_cache in
    let sim =
      Private.with_captured_output ~log:(Private.log "engine-verilator") (fun () ->
          S.create ~clock_names:[ "clock" ] ~verilator_config:O.options.verilator_config ~config
            ~build_dir ~cache f)
    in
    remove_tree build_dir;
    sim
end)

include Make (struct
  let options = default
end)
