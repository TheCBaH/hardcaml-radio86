(* The signal registry check against the fixture's waveform: what the RK fixture registers passes, and
   planted mistakes in its entry are reported with suggestions, never repaired. *)
open I8080_trace
open Rk86_observe

let waveform =
  lazy
    (Discover.signals
       (Hwfrp_native.open_file (Rk86_fixture.vcd (Rk86_fixture.reset @ Rk86_fixture.reset))))

let fixture = Bindings.fixture
let ports = List.assq fixture Bindings.registry

let check ?(binding = fixture) ?(ports = ports) () =
  let sigs = Lazy.force waveform in
  match Registry_check.check ~ports (Profile.probes binding) sigs with
  | [] -> print_endline "agrees"
  | l ->
      List.iter (fun p -> List.iter print_endline (Registry_check.describe Ocaml_binding sigs p)) l

let%expect_test "fixture_registry" =
  check ();
  [%expect {| agrees |}]

(* a path the waveform lacks: the signal it meant is then registered nowhere *)
let%expect_test "planted_missing_path" =
  check
    ~binding:{ fixture with paths = { fixture.paths with bus_addr = "outputs.cpu.bus_addr" } }
    ();
  [%expect
    {|
    bus_addr: outputs.cpu.bus_addr (width 16) is not declared
      candidates:
        bus_addr = "outputs.bus_addr";
    port outputs.bus_addr (width 16) is neither bound nor listed as unobserved
      bind it, or list it with the reason:
        ("outputs.bus_addr", "");
    |}]

let%expect_test "planted_wrong_width" =
  check ~binding:{ fixture with paths = { fixture.paths with bus_data = "outputs.bus_addr" } } ();
  [%expect
    {|
    bus_data: outputs.bus_addr is declared with width 16, registered with 8
      candidates:
        bus_data = "outputs.bus_data";
    port outputs.bus_data (width 8) is neither bound nor listed as unobserved
      bind it, or list it with the reason:
        ("outputs.bus_data", "");
    |}]

let%expect_test "planted_unregistered_port" =
  let unobserved = List.filter (fun (p, _) -> p <> "outputs.obs_row") ports.unobserved in
  check ~ports:{ ports with unobserved } ();
  [%expect
    {|
    port outputs.obs_row (width 16) is neither bound nor listed as unobserved
      bind it, or list it with the reason:
        ("outputs.obs_row", "");
    |}]

let%expect_test "planted_unobserved_list" =
  let unobserved =
    ports.unobserved
    @ [ ("outputs.gone", "renamed"); ("outputs.a", "bound too"); ("inputs.x", " ") ]
  in
  check ~ports:{ scopes = [ "outputs"; "obs" ] :: ports.scopes; unobserved } ();
  [%expect
    {|
    no port is declared in scope outputs.obs
    outputs.gone is listed as unobserved but is not a port
    outputs.a is listed as unobserved and is bound
    inputs.x is listed as unobserved but is not a port
    inputs.x is listed as unobserved without a reason
    |}]

(* a design that is not ours: its registered paths only, with the hints of a manifest *)
let%expect_test "external_manifest" =
  let sigs = Lazy.force waveform in
  let m = Profile.cpu_manifest fixture in
  let signals =
    List.map
      (fun (s : Manifest.signal) ->
        if s.name = "sync" then { s with path = [ "inputs"; "sync" ] } else s)
      m.signals
  in
  List.iter
    (fun p -> List.iter print_endline (Registry_check.describe Json_manifest sigs p))
    (Registry_check.check (Discover.probes { m with signals }) sigs);
  [%expect
    {|
    sync: inputs.sync (width 1) is not declared
      sync: declared as outputs.sync
    |}]
