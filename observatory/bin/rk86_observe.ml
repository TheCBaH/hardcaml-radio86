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

(* the RAM image a run started from, as the models take it *)
let image = function
  | None -> None
  | Some file ->
      let s = In_channel.with_open_bin file In_channel.input_all in
      if String.length s > 0x10000 then die "%s: larger than the address space" file;
      Some s

let ram_arg =
  Arg.(
    value
    & opt (some file) None
    & info [ "ram" ] ~docv:"FILE"
        ~doc:
          "The RAM image, from 0000, that the run started from: the baseline of the models of the \
           machine's memory. Without it a byte is unknown until written.")

let models_dir = "out/rk86/private/observe"

let observe binding trace jsonl text export show ram out () =
  let stats = function
    | Ok (s : Rk86_observe.Observe.stats) ->
        Printf.eprintf "%d master cycles, %d T-states\n" s.cycles s.tstates
    | Error e -> die "%s" e
  in
  let models = ram <> None || out <> None in
  let events = jsonl <> None || text <> None || export <> None || show in
  if events || not models then
    stats
      (Rk86_observe.Export.observe ?jsonl ?text ?export
         ?print:(if show then Some stdout else None)
         binding ~trace);
  if models then
    let dir = Option.value out ~default:models_dir in
    stats (Rk86_observe.Render.models ?ram:(image ram) binding ~trace ~dir)

let observe_cmd =
  Cmd.v
    (Cmd.info "observe"
       ~doc:
         "Decode a waveform into CPU and bus commit events; with $(b,--ram) or $(b,--out), run the \
          models of the machine over them. Their output holds screens.")
    Term.(
      const observe $ binding_arg $ trace_arg
      $ out_opt [ "jsonl" ] "FILE" "Write the events as JSON lines."
      $ out_opt [ "text" ] "FILE" "Write the events as text."
      $ out_opt [ "export" ] "DIR" "Write the replayable export directory."
      $ Arg.(value & flag & info [ "print" ] ~doc:"Print the text events.")
      $ ram_arg
      $ out_opt [ "out" ] "DIR"
          (Printf.sprintf
             "Write the models' records there as models.jsonl, models.txt and perfetto.json. With \
              $(b,--ram) alone: %s."
             models_dir)
      $ Observe_cli.Rss.arg)

let at_conv =
  let parse s =
    let number s = match int_of_string_opt s with Some n when n >= 0 -> Some n | _ -> None in
    let frame =
      if String.starts_with ~prefix:"frame" s && String.length s > 6 && String.contains ":= " s.[5]
      then
        Option.map
          (fun n -> Rk86_observe.Render.Frame n)
          (number (String.sub s 6 (String.length s - 6)))
      else Option.map (fun n -> Rk86_observe.Render.Cycle n) (number s)
    in
    Option.to_result ~none:(`Msg (Printf.sprintf "%S: neither <n> nor frame:<k>" s)) frame
  in
  let print f = function
    | Rk86_observe.Render.Cycle n -> Format.fprintf f "%d" n
    | Frame k -> Format.fprintf f "frame:%d" k
  in
  Arg.conv (parse, print)

let screen binding trace ram at vram =
  let tr = try Hwfrp_native.open_file trace with e -> die "%s: %s" trace (Printexc.to_string e) in
  match Rk86_observe.Render.screen ?ram:(image ram) ~vram binding tr at with
  | Ok l -> List.iter print_endline l
  | Error e -> die "%s" e

let screen_cmd =
  Cmd.v
    (Cmd.info "screen"
       ~doc:
         "Print one field of the screen as the CRTC showed it. The monitor's screens are private.")
    Term.(
      const screen $ binding_arg $ trace_arg $ ram_arg
      $ Arg.(
          required
          & opt (some at_conv) None
          & info [ "at" ] ~docv:"WHEN"
              ~doc:
                "$(i,n): the field being scanned at master cycle $(i,n), or the next; \
                 $(b,frame:)$(i,k): field $(i,k).")
      $ Arg.(
          value & flag
          & info [ "vram" ] ~doc:"Print the video RAM then, instead of what the CRTC showed."))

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

let replay dir () =
  match Rk86_observe.Export.replay ~dir with
  | Ok [] -> Printf.printf "%s: replay is byte exact\n" dir
  | Ok differs ->
      Printf.eprintf "%s: replay differs: %s\n" dir (String.concat ", " differs);
      exit 1
  | Error e -> die "%s" e

let replay_cmd =
  Cmd.v
    (Cmd.info "replay" ~doc:"Observe an export's trace again and compare the events.")
    Term.(
      const replay
      $ Arg.(required & pos 0 (some dir) None & info [] ~docv:"DIR")
      $ Observe_cli.Rss.arg)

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

(* the CPU's reads of the monitor *)
let monitor_reads s =
  List.filter
    (fun (c : Rk86_observe.Commits.commit) ->
      c.owner = Some Cpu && c.write = Some false
      && match c.addr with Some a -> a >= 0xf000 | None -> false)
    s.commits

(* the second master's transfers, which are in time order as the fill targets are, each with the
   target that holds on its master clock *)
let dma_bytes s =
  let fills =
    List.filter_map
      (function Rk86_observe.Events.Crtc (Fill f) -> Some f | _ -> None)
      s.capture.events
  in
  let rec go target (fills : Rk86_observe.Events.fill list) acc = function
    | [] -> List.rev acc
    | (c : Rk86_observe.Commits.commit) :: rest as all -> (
        match fills with
        | f :: later when Rk86_clock.O.(f.cycle <= c.cycle) ->
            go (Some (f.field, f.row)) later acc all
        | _ -> go target fills ((target, c.addr, c.data) :: acc) rest)
  in
  go None fills []
    (List.filter (fun (c : Rk86_observe.Commits.commit) -> c.owner = Some Dma) s.commits)

(* the fields the CRTC displayed to their end, each as its positions *)
let fields s =
  let _, fields =
    List.fold_left
      (fun (current, fields) -> function
        | Rk86_observe.Events.Crtc (Scan p) -> (p :: current, fields)
        | Crtc (Frame _) -> ([], List.rev current :: fields)
        | Bus (Reset _) -> ([], fields)
        | _ -> (current, fields))
      ([], []) s.capture.events
  in
  List.rev fields

(* the codes of a field, without what the cursor and the blinking change *)
let screen =
  List.map (fun (p : Rk86_observe.Events.scan) -> (p.row, p.line, p.column, p.char, p.vsp))

(* whether the last [n] fields show one screen that is not empty *)
let settled n fields =
  match List.rev_map screen fields |> List.filteri (fun k _ -> k < n) with
  | last :: _ as l ->
      List.length l = n
      && List.for_all (( = ) last) l
      && List.exists (fun (_, _, _, char, _) -> char <> Some 0) last
  | [] -> false

let parity binding trace other_binding other settle =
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
  let reads = monitor_reads a in
  counted "monitor reads" reads (monitor_reads b) (List.length reads);
  let bytes = dma_bytes a and shown = fields a in
  let rows = List.length (List.sort_uniq compare (List.map (fun (target, _, _) -> target) bytes)) in
  verdict "DMA bytes by row"
    (bytes = dma_bytes b)
    (Printf.sprintf "%d in %d rows" (List.length bytes) rows);
  verdict "displayed fields" (shown = fields b) (string_of_int (List.length shown));
  Option.iter
    (fun n ->
      let ok = settled n shown && settled n (fields b) && bytes <> [] in
      if not ok then differs := true;
      Printf.printf "the last %d fields show one screen: %s\n" n (if ok then "yes" else "NO"))
    settle;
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
  and settle =
    Arg.(
      value
      & opt (some int) None
      & info [ "settled" ] ~docv:"N"
          ~doc:"Fail unless DMA fed the screen and the last $(docv) whole fields show one screen.")
  in
  let run binding trace name other settle =
    match Rk86_observe.Bindings.find name with
    | Ok b -> parity binding trace b other settle
    | Error e -> die "%s" e
  in
  Cmd.v
    (Cmd.info "parity"
       ~doc:"Compare the observations of two waveforms of one run; status 1 if they differ.")
    Term.(const run $ binding_arg $ trace_arg $ other_binding $ other $ settle)

(* every read of RAM above the reach of the reset shadow against the image and the writes before it *)
let preload binding trace image =
  let image = In_channel.with_open_bin image In_channel.input_all in
  let size = 0x8000 in
  if String.length image <> size then die "the image is not of the whole RAM";
  let module C = Rk86_observe.Commits in
  let _, _, reads, before, after, differ =
    List.fold_left
      (fun ((ram, written, reads, before, after, differ) as st) -> function
        | Rk86_observe.Events.Bus o -> (
            let ram' = C.Mem_fold.step ram o in
            match o with
            | Commit ({ addr = Some a; _ } as c) when a < size && c.write = Some true ->
                (ram', written || c.owner = Some Cpu, reads, before, after, differ)
            | Commit ({ addr = Some a; _ } as c) when a >= 0x1000 && a < size ->
                let same = c.data <> None && c.data = C.Mem_fold.byte ram a in
                let count b n = if b then n + 1 else n in
                ( ram',
                  written,
                  reads + 1,
                  count (not written) before,
                  count (c.epoch > 0) after,
                  count (not same) differ )
            | _ -> (ram', written, reads, before, after, differ))
        | _ -> st)
      (C.Mem_fold.create ~size ~baseline:image (), false, 0, 0, 0, 0)
      (side binding trace).capture.events
  in
  Printf.printf
    "%s: RAM reads %d, %d before the CPU's first write, %d after a RESET; %d not as the image and \
     the writes before them leave it\n"
    binding.name reads before after differ;
  if differ > 0 || before = 0 || after = 0 then exit 1

let preload_cmd =
  let image =
    Arg.(
      required
      & opt (some file) None
      & info [ "image" ] ~docv:"FILE" ~doc:"The RAM image the run started from.")
  in
  Cmd.v
    (Cmd.info "preload"
       ~doc:
         "Check that a loaded RAM image reads back, before the CPU's first write and after a \
          RESET; status 1 if not.")
    Term.(const preload $ binding_arg $ trace_arg $ image)

(* a case's two runs: MAME's files from rk86.lua and the RTL's from rk86_run reference *)
let compare_case case mame_dir rtl_dir out =
  let name = Filename.remove_extension (Filename.basename case) in
  let case =
    match Rk86.Case.parse (In_channel.with_open_bin case In_channel.input_all) with
    | Ok c -> c
    | Error e -> die "%s: %s" case e
  in
  let read dir ext =
    try Some (In_channel.with_open_bin (Filename.concat dir (name ^ ext)) In_channel.input_all)
    with Sys_error _ -> None
  in
  let text dir ext = Option.value ~default:"" (read dir ext) in
  let r =
    if case.response <> None then
      Rk86.Compare.run_game ~case
        ~mame:
          (Rk86.Compare.mame_game_side ~lines:(text mame_dir ".lines") ~ram:(text mame_dir ".ram")
             ~resp_ram:(text mame_dir ".response.ram") ~sel:(read mame_dir ".pix.sel"))
        ~rtl:
          (Rk86.Compare.rtl_game_side ~lines:(text rtl_dir ".rtl.lines")
             ~ram:(text rtl_dir ".rtl.ram")
             ~resp_ram:(text rtl_dir ".rtl.response.ram")
             ~sel:(read rtl_dir ".rtl.sel") ~rev:(read rtl_dir ".rtl.rev"))
    else
      let mame =
        Rk86.Compare.mame_side ~lines:(text mame_dir ".lines") ~ram:(text mame_dir ".ram")
          ~sel:(read mame_dir ".pix.sel") ~prev:(read mame_dir ".pix.prev")
      and rtl =
        Rk86.Compare.rtl_side ~lines:(text rtl_dir ".rtl.lines") ~ram:(text rtl_dir ".rtl.ram")
          ~sel:(read rtl_dir ".rtl.sel") ~prev:(read rtl_dir ".rtl.prev")
      in
      Rk86.Compare.run ~case ~mame ~rtl
  in
  List.iter
    (fun (c : Rk86.Mame.check) ->
      match c.verdict with
      | Ok () -> Printf.printf "%s: %s ok\n" name c.name
      | Error e -> Printf.printf "%s: %s FAILED: %s\n" name c.name e)
    r.checks;
  let matched = List.for_all (fun (c : Rk86.Mame.check) -> Result.is_ok c.verdict) r.checks in
  let summary =
    {
      Rk86_summary.case = name;
      counts =
        [
          ("cells", Rk86.Grid.columns * Rk86.Grid.rows);
          ("compared_bytes", r.compared_bytes);
          ("differing_bytes", r.differing_bytes);
          ("differing_cells", r.differing_cells);
          ( "failed_checks",
            List.length
              (List.filter (fun (c : Rk86.Mame.check) -> Result.is_error c.verdict) r.checks) );
        ]
        @ r.counts;
      matched;
      ranges = List.map (fun (first, last) -> { Rk86_summary.first; last }) r.differences;
    }
  in
  (match Rk86_summary.write ~out summary with Ok () -> () | Error e -> die "summary: %s" e);
  if not matched then exit 1

let compare_cmd =
  Cmd.v
    (Cmd.info "compare"
       ~doc:
         "Compare a case on the RTL (rk86_run reference) and on MAME (rk86-mame.sh) from their \
          files, and write the sanitized summary under OUT/rk86/summary. Status 1 on a difference.")
    Term.(
      const compare_case
      $ Arg.(required & pos 0 (some file) None & info [] ~docv:"CASE")
      $ Arg.(required & opt (some dir) None & info [ "mame" ] ~docv:"DIR" ~doc:"MAME's files.")
      $ Arg.(required & opt (some dir) None & info [ "rtl" ] ~docv:"DIR" ~doc:"The RTL's files.")
      $ Arg.(value & opt string "out" & info [ "out" ] ~docv:"OUT" ~doc:"The output directory."))

(* what the RTL's run of a game case shows of the response: status 0 seen, 1 a valid capture with no
   change, 2 no evidence *)
let response_case case rtl_dir =
  let name = Filename.remove_extension (Filename.basename case) in
  let case =
    match Rk86.Case.parse (In_channel.with_open_bin case In_channel.input_all) with
    | Ok c -> c
    | Error e -> die "%s: %s" case e
  in
  let text ext =
    try In_channel.with_open_bin (Filename.concat rtl_dir (name ^ ext)) In_channel.input_all
    with Sys_error _ -> ""
  in
  match
    Rk86.Compare.rtl_response ~case ~lines:(text ".rtl.lines") ~ram:(text ".rtl.ram")
      ~resp_ram:(text ".rtl.response.ram")
  with
  | Rk86.Compare.Seen n -> Printf.printf "%s: response seen, %d bytes changed\n" name n
  | Unseen ->
      Printf.printf "%s: no response\n" name;
      exit 1
  | Invalid e ->
      Printf.printf "%s: no evidence: %s\n" name e;
      exit 2

let response_cmd =
  Cmd.v
    (Cmd.info "response"
       ~doc:
         "Whether the RTL's run of a game case (rk86_run reference) shows the program's response. \
          Status 0: the response range changed between the two snapshots; 1: the run is valid and \
          it did not; 2: the run is no evidence.")
    Term.(
      const response_case
      $ Arg.(required & pos 0 (some file) None & info [] ~docv:"CASE")
      $ Arg.(required & pos 1 (some dir) None & info [] ~docv:"RTL" ~doc:"The RTL's files."))

(* the verdict of a lockstep: counts, and where a divergence is; the monitor's bytes stay out *)
let lockstep binding trace ram () =
  let tr = try Hwfrp_native.open_file trace with e -> die "%s: %s" trace (Printexc.to_string e) in
  let ram = Option.value ~default:"" (image ram) in
  let r =
    match Rk86_observe.Lockstep_rk86.run_trace ~rom:Rk86.Roms.monitor ~ram binding tr with
    | Ok r -> r
    | Error l -> die "%s" (String.concat "\n" l)
  in
  let l = r.lockstep and c = r.counts in
  Printf.printf "%d agree, %d without registers, %d cut short; %d epoch(s), %d cut by RESET\n"
    l.compared l.partial l.tail r.epochs r.cut;
  Printf.printf "READY waits %d, HOLD %d\n" l.waits l.held;
  Printf.printf "reads: shadow %d, rom %d, ram %d, device %d, open %d\n" c.shadow_reads c.rom_reads
    c.ram_reads c.device_reads c.open_reads;
  Printf.printf "writes: ram %d, device %d; second master: %d reads, %d writes\n" c.ram_writes
    c.device_writes c.master_reads c.master_writes;
  Option.iter
    (fun (d : I8080_trace.Lockstep.divergence) ->
      Printf.printf "DIVERGENCE at %04x: %s\n" (Option.value d.pc ~default:0) d.what)
    l.divergence;
  (match r.ram_differs with
  | None -> print_endline "RAM: as the records leave it"
  | Some (a, _, _) -> Printf.printf "RAM differs at %04x\n" a);
  if l.divergence <> None || r.ram_differs <> None then exit 1

let lockstep_cmd =
  Cmd.v
    (Cmd.info "lockstep"
       ~doc:
         "Run Rivet's model of the 8080 on the RK map in lockstep with the instructions of a \
          waveform: every transfer, register and T-state count must agree. Nothing printed holds \
          ROM bytes.")
    Term.(const lockstep $ binding_arg $ trace_arg $ ram_arg $ Observe_cli.Rss.arg)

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
          [
            observe_cmd;
            screen_cmd;
            check_cmd;
            replay_cmd;
            parity_cmd;
            preload_cmd;
            compare_cmd;
            response_cmd;
            lockstep_cmd;
            bindings_cmd;
          ]))
