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

(* what two observations of one run must share; nothing printed holds ROM bytes *)
type side = {
  capture : Observe.capture;
  commits : Rk86_observe.Commits.commit list;
  text : string list;
}

let side binding trace =
  let tr = try Hwfrp_native.open_file trace with e -> die "%s: %s" trace (Printexc.to_string e) in
  match Observe.run binding tr with
  | Error l -> die "%s" (String.concat "\n" l)
  | Ok capture ->
      let commits =
        List.filter_map
          (function Rk86_observe.Events.Bus (Commit c) -> Some c | _ -> None)
          capture.events
      in
      { capture; commits; text = List.filter_map Rk86_observe.Events.to_text capture.events }

(* the CPU's commits that fall on a master sample with a T-state, and all of them *)
let on_tstates s =
  let ticks = Hashtbl.create 65536 in
  List.iter (fun (cycle, _) -> Hashtbl.replace ticks cycle ()) s.capture.frames;
  let cpu = List.filter (fun (c : Rk86_observe.Commits.commit) -> c.owner = Some Cpu) s.commits in
  let on = List.filter (fun (c : Rk86_observe.Commits.commit) -> Hashtbl.mem ticks c.cycle) cpu in
  (List.length on, List.length cpu)

(* the reads of the CRTC's status register as the CPU's bus model decodes them from the pins *)
let status_reads s =
  List.filter
    (function
      | Rk86_observe.Events.Cpu { ev = I8080_trace.Events.Bus (Done x); _ } ->
          x.addr = Some 0xc001 && x.kind = I8080_trace.Bus.Mem_read
      | _ -> false)
    s.capture.events

let final_registers s = match List.rev s.capture.frames with (_, f) :: _ -> f.regs | [] -> None

let parity binding trace other_binding other =
  let a = side binding trace and b = side other_binding other in
  let differs = ref false in
  let verdict what same detail =
    if not same then differs := true;
    Printf.printf "%s: %s, %s\n" what (if same then "identical" else "DIFFER") detail
  in
  let counted what x y n = verdict what (x = y && n > 0) (string_of_int n) in
  counted "master cycles" a.capture.stats.cycles b.capture.stats.cycles a.capture.stats.cycles;
  counted "T-states" a.capture.stats.tstates b.capture.stats.tstates a.capture.stats.tstates;
  counted "commit stream" a.commits b.commits (List.length a.commits);
  counted "decoded status reads" (status_reads a) (status_reads b) (List.length (status_reads a));
  let regs = final_registers a in
  verdict "CPU registers at the end"
    (regs = final_registers b && regs <> None)
    (match regs with Some { pc = Some pc; _ } -> Printf.sprintf "pc %04x" pc | _ -> "unknown");
  let rec first_difference k = function
    | x :: xs, y :: ys when String.equal x y -> first_difference (k + 1) (xs, ys)
    | [], [] -> None
    | _ -> Some k
  in
  (match first_difference 1 (a.text, b.text) with
  | None -> verdict "events" (a.text <> []) (string_of_int (List.length a.text))
  | Some k -> verdict "events" false (Printf.sprintf "from line %d" k));
  List.iter
    (fun ((binding : Profile.binding), s) ->
      let on, all = on_tstates s in
      Printf.printf "%s: %d of %d CPU commits on a T-state sample\n" binding.name on all;
      if on <> all || all = 0 then differs := true)
    [ (binding, a); (other_binding, b) ];
  if !differs then exit 1

let parity_cmd =
  let other_binding =
    Arg.(
      required
      & opt (some string) None
      & info [ "other-binding" ] ~docv:"NAME" ~doc:"The compiled binding of the other waveform.")
  and other =
    Arg.(
      required
      & opt (some file) None
      & info [ "other" ] ~docv:"FST" ~doc:"The other waveform of the same run.")
  in
  let run binding trace name other =
    match Rk86_observe.Bindings.find name with
    | Ok b -> parity binding trace b other
    | Error e -> die "%s" e
  in
  Cmd.v
    (Cmd.info "parity"
       ~doc:"Compare the observations of two waveforms of one run; status 1 if they differ.")
    Term.(const run $ binding_arg $ trace_arg $ other_binding $ other)

let bindings () =
  List.iter
    (fun (b : Profile.binding) -> Printf.printf "%s: %s\n" b.name b.description)
    Rk86_observe.Bindings.all

let bindings_cmd =
  Cmd.v (Cmd.info "bindings" ~doc:"List the compiled bindings.") Term.(const bindings $ const ())

let () =
  exit
    (Cmd.eval
       (Cmd.group (Cmd.info "rk86_observe")
          [ observe_cmd; check_cmd; replay_cmd; parity_cmd; bindings_cmd ]))
