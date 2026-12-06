(* Every signal registry against a waveform of its producer: local/manifest.json (the System top),
   thirdparty/vm80a/manifest.json (not ours: its paths only) and the RK86 bindings. Each registry
   needs a waveform, so a new binding cannot be added without one. *)
open Cmdliner
open I8080_trace

let die fmt =
  Printf.ksprintf
    (fun s ->
      prerr_endline s;
      exit 2)
    fmt

type registry = {
  name : string;
  source : Registry_check.source;
  probes : Discover.probe list;
  ports : Registry_check.ports option;
}

let manifest name ?ports file =
  match Manifest.load file with
  | Ok m -> { name; source = Json_manifest; probes = Discover.probes m; ports }
  | Error e -> die "%s: %s" file e

let bound (b, ports) =
  {
    name = b.Rk86_observe.Profile.name;
    source = Ocaml_binding;
    probes = Rk86_observe.Profile.probes b;
    ports = Some ports;
  }

let check r file =
  let sigs =
    try Discover.signals (Hwfrp_native.open_file file)
    with e -> die "%s: %s" file (Printexc.to_string e)
  in
  match Registry_check.check ?ports:r.ports r.probes sigs with
  | [] ->
      Printf.printf "signals-check: %s: %d registered paths%s agree with %s\n" r.name
        (List.length r.probes)
        (Option.fold r.ports ~none:"" ~some:(fun (p : Registry_check.ports) ->
             Printf.sprintf " and %d unobserved ports" (List.length p.unobserved)))
        (Filename.basename file);
      true
  | problems ->
      Printf.printf "signals-check: %s: %d problems in %s\n" r.name (List.length problems) file;
      List.iter
        (fun p -> List.iter print_endline (Registry_check.describe r.source sigs p))
        problems;
      false

let run cpu vm80a waveforms =
  let registries =
    manifest "cpu" ~ports:I8080_rtl_trace.Cpu_registry.ports cpu
    :: manifest "vm80a" vm80a
    :: List.map bound Rk86_observe.Bindings.registry
  in
  List.iter
    (fun (n, _) ->
      if not (List.exists (fun r -> r.name = n) registries) then die "no registry %S" n)
    waveforms;
  let ok =
    List.map
      (fun r ->
        match List.assoc_opt r.name waveforms with
        | Some file -> check r file
        | None ->
            Printf.printf "signals-check: %s: no waveform of its producer\n" r.name;
            false)
      registries
  in
  if not (List.for_all Fun.id ok) then exit 1

let manifest_arg name doc = Arg.(required & opt (some file) None & info [ name ] ~docv:"FILE" ~doc)

let () =
  exit
    (Cmd.eval
       (Cmd.v
          (Cmd.info "signals_check"
             ~doc:"Compare every signal registry with a waveform of its producer.")
          Term.(
            const run
            $ manifest_arg "cpu-manifest" "The manifest of the Hardcaml core."
            $ manifest_arg "vm80a-manifest" "The manifest of vm80a_sim."
            $ Arg.(
                value
                & pos_all (pair ~sep:'=' string file) []
                & info [] ~docv:"NAME=WAVEFORM" ~doc:"A waveform for the registry of that name."))))
