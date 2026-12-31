module Clock = Rk86_clock
module Events = Rk86_stream.Events
module Samples = Rk86_stream.Samples
module Bus = I8080_core.Bus
module Instr = I8080_core.Instr

let hex = function Some v -> Printf.sprintf "%x" v | None -> "~"

let transfer (c : Bus.cycle) =
  Printf.sprintf "%s status=%s a=%s d=%s waits=%d epoch=%d" (Bus.kind_name c.kind) (hex c.status)
    (hex c.addr) (hex c.data) c.waits c.epoch

let regs = function
  | None -> "unobserved"
  | Some r ->
      String.concat "," (List.map (fun n -> hex (I8080_core.Regs.get r n)) I8080_core.Regs.names)

let cpu : I8080_core.Events.t -> string option = function
  | Instr (Instruction i) ->
      Some
        (Printf.sprintf "instr %s %s [%s] %dT %s -> %s epoch=%d complete=%b %s {%s}" (hex i.pc)
           (Option.value i.text ~default:"?")
           (I8080_core.Events.bytes_text i.bytes)
           i.tstates (regs i.before) (regs i.after) i.epoch i.complete i.why
           (String.concat "; " (List.map transfer i.accesses)))
  | Instr (Halt_evidence { samples; _ }) ->
      Some ("halt " ^ String.concat " " (List.map (fun (_, a, pc) -> hex a ^ "," ^ hex pc) samples))
  | Instr (Note { msg; _ }) | Bus (Note { msg; _ }) -> Some ("note " ^ msg)
  | Bus (Done c) -> Some ("xfer " ^ transfer c)
  | Bus (Abandoned { cycle; why }) -> Some ("abandoned " ^ transfer cycle ^ " " ^ why)
  | Bus (Reset { epoch; _ }) -> Some (Printf.sprintf "reset epoch=%d" epoch)
  | Bus (Start _) -> None
  | End _ -> Some "end"

let is_note : I8080_core.Events.t -> bool = function
  | Instr (Note _) | Bus (Note _) -> true
  | _ -> false

let events ~c ~(to_ : Samples.tier) ~live ~reference =
  let since x = Clock.O.(x >= c) in
  (* the first whole instruction after the switch: a note before it may be of the capture's start *)
  let whole =
    List.find_map
      (function
        | Events.Cpu { first = Some f; cycle; ev = Instr (Instruction _) } when since f ->
            Some cycle
        | _ -> None)
      reference
  in
  (* RESET high at [c]: the CPU ticks are held, so no CPU has seen it yet, and only the run from
     boot says so at the first tick after the release *)
  let held =
    let rec release = function
      | [] -> None
      | Events.Action { cycle; marker = Reset | Load_start _ } :: _ when since cycle -> None
      | Reset_release { cycle } :: _ when since cycle -> Some cycle
      | _ :: rest -> release rest
    in
    release reference
  in
  let unseen cycle =
    Option.fold held ~none:false ~some:(fun r -> Clock.O.(cycle >= r) && Clock.diff cycle r < 64)
  in
  let line (e : Events.t) =
    match e with
    | Cpu { cycle; ev = Bus (Reset _); _ } when unseen cycle -> None
    | Cpu { first; cycle; ev } ->
        let kept =
          match first with
          | Some f -> since f
          | None ->
              since cycle
              && ((not (is_note ev))
                 || Option.fold whole ~none:false ~some:(fun w -> Clock.O.(cycle >= w)))
        in
        if not kept then None
        else
          Option.map
            (fun s ->
              Printf.sprintf "%s %s cpu %s"
                (Option.fold first ~none:"-" ~some:Clock.to_string)
                (Clock.to_string cycle) s)
            (cpu ev)
    | Dma d when to_ = Full && Clock.equal d.cycle c -> None
    | Action { cycle; marker } ->
        let what =
          match marker with
          | Keys { applied; keys; modifiers } ->
              Printf.sprintf "keys %Lx %x applied %s" keys modifiers (Clock.to_string applied)
          | Reset -> "reset"
          | Load_start _ -> "load start"
          | Load_done _ -> "load done"
        in
        Some (Clock.to_string cycle ^ " " ^ what)
    | e -> Events.to_text e
  in
  (* not [List.filter_map]: Melange would take a frame of the stack for each event *)
  let lines l =
    List.rev
      (List.fold_left (fun acc e -> match line e with Some s -> s :: acc | None -> acc) [] l)
  in
  (lines live, lines reference)

let snapshot ~c (s : Rk86_session.Decode.snapshot option) =
  Option.bind s (fun s -> if Clock.O.(s.cycle >= c) then Some s else None)
