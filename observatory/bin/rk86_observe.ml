open Cmdliner
module Observe = Rk86_observe.Observe
module Profile = Rk86_observe.Profile

let die fmt =
  Printf.ksprintf
    (fun s ->
      prerr_endline s;
      exit 2)
    fmt

(* a compiled binding by name, or an external one from a file *)
let binding_arg =
  let select name file =
    match (name, file) with
    | Some n, None -> (
        match Rk86_observe.Bindings.find n with Ok b -> `Ok b | Error e -> `Error (false, e))
    | None, Some f -> (
        match Rk86_observe.Binding_file.load f with
        | Ok m -> `Ok m.binding
        | Error e -> `Error (false, e))
    | _ -> `Error (true, "exactly one of --binding and --manifest is needed")
  in
  Term.(
    ret
      (const select
      $ Arg.(
          value
          & opt (some string) None
          & info [ "binding" ] ~docv:"NAME"
              ~doc:"A binding compiled into this program (see $(b,bindings)).")
      $ Arg.(
          value
          & opt (some file) None
          & info [ "manifest" ] ~docv:"FILE"
              ~doc:"A binding from a file, as an export's manifest.json.")))

let trace_arg =
  Arg.(required & opt (some file) None & info [ "trace" ] ~docv:"FST" ~doc:"Waveform (FST or VCD).")

let out_opt names docv doc = Arg.(value & opt (some string) None & info names ~docv ~doc)

let observe binding trace jsonl text export show =
  match
    Rk86_observe.Export.observe ?jsonl ?text ?export
      ?print:(if show then Some stdout else None)
      binding ~trace
  with
  | Ok s -> Printf.eprintf "%d master cycles, %d T-states\n" s.cycles s.tstates
  | Error e -> die "%s" e

let observe_cmd =
  Cmd.v
    (Cmd.info "observe" ~doc:"Decode a waveform into CPU and bus commit events.")
    Term.(
      const observe $ binding_arg $ trace_arg
      $ out_opt [ "jsonl" ] "FILE" "Write the events as JSON lines."
      $ out_opt [ "text" ] "FILE" "Write the events as text."
      $ out_opt [ "export" ] "DIR" "Write the replayable export directory."
      $ Arg.(value & flag & info [ "print" ] ~doc:"Print the text events."))

let check (b : Profile.binding) trace =
  let tr = try Hwfrp_native.open_file trace with e -> die "%s: %s" trace (Printexc.to_string e) in
  match Observe.bind_check b tr with
  | Ok () -> Printf.printf "%s: every role of %s is in the trace\n" trace b.name
  | Error l ->
      List.iter prerr_endline l;
      exit 1

let check_cmd =
  Cmd.v
    (Cmd.info "check" ~doc:"Check that every role of the binding resolves in the trace.")
    Term.(const check $ binding_arg $ trace_arg)

let replay dir =
  match Rk86_observe.Export.replay ~dir with
  | Ok [] -> Printf.printf "%s: replay is byte exact\n" dir
  | Ok differs ->
      Printf.eprintf "%s: replay differs: %s\n" dir (String.concat ", " differs);
      exit 1
  | Error e -> die "%s" e

let replay_cmd =
  Cmd.v
    (Cmd.info "replay" ~doc:"Observe an export's trace again and compare the events.")
    Term.(const replay $ Arg.(required & pos 0 (some dir) None & info [] ~docv:"DIR"))

let bindings () =
  List.iter
    (fun (b : Profile.binding) -> Printf.printf "%s: %s\n" b.name b.description)
    Rk86_observe.Bindings.all

let bindings_cmd =
  Cmd.v (Cmd.info "bindings" ~doc:"List the compiled bindings.") Term.(const bindings $ const ())

let () =
  exit
    (Cmd.eval
       (Cmd.group (Cmd.info "rk86_observe") [ observe_cmd; check_cmd; replay_cmd; bindings_cmd ]))
