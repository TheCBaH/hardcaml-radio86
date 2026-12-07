open Cmdliner
open Rk86

let read_file f = In_channel.with_open_bin f In_channel.input_all

let die fmt =
  Printf.ksprintf
    (fun s ->
      prerr_endline s;
      exit 2)
    fmt

let with_out file f =
  match file with
  | None -> f None
  | Some file -> Out_channel.with_open_bin file (fun oc -> f (Some oc))

let run scenario case cycles ram ram_out keys vcd stimulus =
  let scenario =
    match (scenario, case) with
    | _, None -> scenario
    | None, Some file -> (
        let name = Filename.remove_extension (Filename.basename file) in
        match Case.parse (read_file file) with
        | Ok c -> Some (Scenario.of_case ~name c)
        | Error e -> die "%s: %s" file e)
    | Some _, Some _ -> die "--scenario and --case are runs of their own"
  in
  let keys =
    Option.map
      (fun f ->
        match Keyboard.Script.parse (read_file f) with Ok s -> s | Error e -> die "%s: %s" f e)
      keys
  in
  let ram =
    match (ram, scenario) with
    | Some f, _ -> read_file f
    | None, Some (s : Scenario.t) -> s.ram
    | None, None -> ""
  in
  Option.iter
    (fun f -> Out_channel.with_open_bin f (fun oc -> output_string oc (Sim.image ram)))
    ram_out;
  with_out vcd (fun vcd ->
      with_out stimulus (fun stim ->
          let stimulus = Option.map (fun oc line -> output_string oc (line ^ "\n")) stim in
          let t = try Sim.create ?vcd ?stimulus ~ram () with Invalid_argument e -> die "%s" e in
          Option.iter (Sim.play t) keys;
          (match scenario with
          | Some s -> s.drive t
          | None ->
              while t.cycles < cycles do
                Sim.cycle t
              done);
          Sim.finish t;
          Printf.printf "%d master cycles, pc %04x\n" t.cycles (Sim.get t.o.regs.pc)))

let file_opt name doc = Arg.(value & opt (some string) None & info [ name ] ~docv:"FILE" ~doc)

let run_cmd =
  Cmd.v
    (Cmd.info "run"
       ~doc:"Run the machine in Cyclesim. Its waveform holds ROM bytes: keep it private.")
    Term.(
      const run
      $ Arg.(
          value
          & opt (some (enum (List.map (fun (s : Scenario.t) -> (s.name, s)) Scenario.all))) None
          & info [ "scenario" ] ~docv:"NAME"
              ~doc:"A run that ends by itself, over its own RAM image, instead of --cycles.")
      $ file_opt "case"
          "The run of a case file (local/rk86/cases): its image and keys, past its checkpoint to \
           the field that shows the screen then."
      $ Arg.(value & opt int 100_000 & info [ "cycles" ] ~docv:"N" ~doc:"Master clocks to run.")
      $ file_opt "ram" "The RAM image, from 0000; zeros without it and after it."
      $ file_opt "ram-out" "The whole RAM image the run started from, for the Verilator bench."
      $ file_opt "keys"
          "Key presses: a stimulus of key statements, $(b,key <name> down|up @<n>), $(i,n) \
           counting CPU clocks from the release of RESET."
      $ file_opt "vcd" "Vcd.wrap waveform."
      $ file_opt "stim-out" "The inputs as applied, for the Verilator bench.")

let verilog top output =
  let circuit =
    match top with
    | `Top -> Top.circuit ~simulation:true ()
    | `Synthesis -> Top.circuit ~simulation:false ()
    | `Ram ->
        let module C = Hardcaml.Circuit.With_interface (Ram.I) (Ram.O) in
        C.create_exn ~name:"rk86_ram" (Ram.create ?loader:None)
    | (`Monitor | `Font) as rom ->
        let name, contents =
          match rom with
          | `Monitor -> ("rk86_monitor_rom", Roms.monitor)
          | `Font -> ("rk86_font_rom", Roms.font)
        in
        let open Hardcaml.Signal in
        let clock = input "clock" 1 and rd = input "rd" 1 in
        let addr =
          input "addr" (Hardcaml.Signal.num_bits_to_represent (String.length contents - 1))
        in
        Hardcaml.Circuit.create_exn ~name [ output "rdata" (Rom.create ~clock ~contents ~rd ~addr) ]
  in
  match output with
  | None -> Hardcaml.Rtl.print Verilog circuit
  | Some f ->
      Out_channel.with_open_bin f (fun oc ->
          Hardcaml.Rtl.output ~output_mode:(To_channel oc) Verilog circuit)

let verilog_cmd =
  Cmd.v
    (Cmd.info "verilog" ~doc:"Write Verilog. The machine's holds ROM bytes.")
    Term.(
      const verilog
      $ Arg.(
          value
          & opt
              (enum
                 [
                   ("top", `Top);
                   ("synthesis", `Synthesis);
                   ("ram", `Ram);
                   ("monitor", `Monitor);
                   ("font", `Font);
                 ])
              `Top
          & info [ "top" ] ~docv:"TOP"
              ~doc:
                "$(b,top) (the simulation build of the machine, with the RAM loader and the \
                 bench's inputs), $(b,synthesis) (the machine alone) or $(b,ram) (the RAM alone, \
                 the loader tied off), or $(b,monitor) or $(b,font) (the ROM alone, as the machine \
                 reads it).")
      $ file_opt "output" "Default: standard output.")

let rec mkdir_p dir =
  if not (Sys.file_exists dir) then (
    mkdir_p (Filename.dirname dir);
    Sys.mkdir dir 0o755)

let roms dir =
  mkdir_p dir;
  List.iter
    (fun (name, bytes) ->
      Out_channel.with_open_bin (Filename.concat dir name) (fun oc -> output_string oc bytes))
    [ ("bios.rom", Roms.monitor); ("radio86.fnt", Roms.font) ]

let roms_cmd =
  Cmd.v
    (Cmd.info "roms"
       ~doc:"Write the ROM set of MAME's radio86. The files are ROM bytes: keep them private.")
    Term.(
      const roms
      $ Arg.(required & opt (some string) None & info [ "out" ] ~docv:"DIR" ~doc:"The directory."))

let mame_plan case out =
  let name = Filename.remove_extension (Filename.basename case) in
  match Case.parse (read_file case) with
  | Error e -> die "%s: %s" case e
  | Ok c ->
      let file ext = Filename.concat out (name ^ ext) in
      Out_channel.with_open_bin (file ".ram-in") (fun oc -> output_string oc (Case.image c));
      Out_channel.with_open_bin (file ".plan") (fun oc ->
          output_string oc (Mame.plan ~name ~ram:(file ".ram-in") c))

let mame_plan_cmd =
  Cmd.v
    (Cmd.info "mame-plan" ~doc:"Write the plan and the RAM image of a case for the MAME driver.")
    Term.(
      const mame_plan
      $ Arg.(required & pos 0 (some file) None & info [] ~docv:"CASE")
      $ Arg.(required & opt (some dir) None & info [ "out" ] ~docv:"DIR" ~doc:"The directory."))

let bench_plan case out =
  let name = Filename.remove_extension (Filename.basename case) in
  match Case.parse (read_file case) with
  | Error e -> die "%s: %s" case e
  | Ok c -> (
      match Bench_plan.keys c with
      | Error e -> die "%s: %s" case e
      | Ok keys ->
          let file ext = Filename.concat out (name ^ ext) in
          Out_channel.with_open_bin (file ".ram") (fun oc -> output_string oc (Case.image c));
          Out_channel.with_open_bin (file ".keys") (fun oc -> output_string oc keys))

let bench_plan_cmd =
  Cmd.v
    (Cmd.info "bench-plan"
       ~doc:"Write the RAM image and the key script of a case for the Verilator bench of long runs.")
    Term.(
      const bench_plan
      $ Arg.(required & pos 0 (some file) None & info [] ~docv:"CASE")
      $ Arg.(required & opt (some dir) None & info [ "out" ] ~docv:"DIR" ~doc:"The directory."))

let mame_check case dir =
  let name = Filename.remove_extension (Filename.basename case) in
  let case = match Case.parse (read_file case) with Ok c -> c | Error e -> die "%s: %s" case e in
  let file ext = Filename.concat dir (name ^ ext) in
  let read ext = try Some (read_file (file ext)) with Sys_error _ -> None in
  let text = Option.value ~default:"" (read ".lines") in
  let events = Mame.events text in
  let checks =
    if case.response <> None then
      Mame.check_game ~case ~events ~text
        ~ram:(Option.value ~default:"" (read ".ram"))
        ~resp_ram:(Option.value ~default:"" (read ".response.ram"))
        ~sel:(read ".pix.sel") ~resp:(read ".pix.resp")
    else
      Mame.check ~case ~events
        ~ram:(Option.value ~default:"" (read ".ram"))
        ~sel:(read ".pix.sel") ~prev:(read ".pix.prev") ~alt:(read ".pix.alt")
  in
  Out_channel.with_open_bin (file ".json") (fun oc -> output_string oc (Mame.report ~name checks));
  List.iter
    (fun (c : Mame.check) ->
      match c.verdict with
      | Ok () -> Printf.printf "%s: %s ok\n" name c.name
      | Error e -> Printf.printf "%s: %s FAILED: %s\n" name c.name e)
    checks;
  if List.exists (fun (c : Mame.check) -> Result.is_error c.verdict) checks then exit 1

let mame_check_cmd =
  Cmd.v
    (Cmd.info "mame-check"
       ~doc:"Check what MAME's run of a case left in DIR and write <case>.json beside it.")
    Term.(
      const mame_check
      $ Arg.(required & pos 0 (some file) None & info [] ~docv:"CASE")
      $ Arg.(required & opt (some dir) None & info [ "out" ] ~docv:"DIR" ~doc:"The directory."))

let reference case out =
  let name = Filename.remove_extension (Filename.basename case) in
  match Case.parse (read_file case) with
  | Error e -> die "%s: %s" case e
  | Ok c -> Capture.write ~dir:out ~name (Capture.run c)

let reference_cmd =
  Cmd.v
    (Cmd.info "reference"
       ~doc:
         "Run a case in Cyclesim, without a waveform, and write what rk86_observe compare takes of \
          it: <case>.rtl.{lines,ram,sel,prev}. They hold ROM bytes and screens: keep them private.")
    Term.(
      const reference
      $ Arg.(required & pos 0 (some file) None & info [] ~docv:"CASE")
      $ Arg.(required & opt (some dir) None & info [ "out" ] ~docv:"DIR" ~doc:"The directory."))

let () =
  exit
    (Cmd.eval
       (Cmd.group (Cmd.info "rk86_run")
          [
            run_cmd;
            verilog_cmd;
            roms_cmd;
            mame_plan_cmd;
            mame_check_cmd;
            reference_cmd;
            bench_plan_cmd;
          ]))
