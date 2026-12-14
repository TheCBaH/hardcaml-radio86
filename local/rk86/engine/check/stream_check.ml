(* The events of the Cyclesim engine's sample stream and of the Verilator bench's waveform of the same
   run must be those of hwfrp over that waveform (binding top-verilator) and of Observe.of_samples
   over the engine's stream, to the last clock. The run is the stimulus the bench replays, over its
   RAM image. Only counts and verdicts are printed: the events hold the machine's bytes.
   usage: stream_check --stim FILE --image FILE --vcd FILE *)
module Samples = Rk86_observe.Samples
module Observe = Rk86_observe.Observe
module Events = Rk86_observe.Events
module E = Rk86_engine.Cyclesim_engine

let die fmt =
  Printf.ksprintf
    (fun s ->
      prerr_endline ("stream_check: " ^ s);
      exit 2)
    fmt

let read file =
  try In_channel.with_open_bin file In_channel.input_all with Sys_error e -> die "%s" e

(* the stimulus: what the engine starts with, the keys it is given, and the end *)
let stimulus text =
  let keys = ref [] and last = ref None in
  List.iter
    (fun line ->
      match String.split_on_char ' ' (String.trim line) with
      | [ "" ] -> ()
      | [ cycle; port; value ] -> (
          let cycle = int_of_string cycle and value = Int64.of_string ("0x" ^ value) in
          match port with
          | "end" -> last := Some cycle
          | ("keys" | "modifiers") when cycle > 0 -> keys := (cycle, port, value) :: !keys
          | "rst_in" when cycle = Rk86.Sim.reset_clocks && value = 0L -> ()
          | ("rst_in" | "ready" | "tape_in") when cycle = 0 && value = 1L -> ()
          | "keys" | "modifiers" | "hold" | "drq" | "owner_dma" | "dma_a" | "dma_dout" | "dma_read"
          | "dma_write" | "dma_xfer"
            when cycle = 0 && value = 0L ->
              ()
          | _ -> die "the engine cannot reproduce the stimulus line %S" line)
      | _ -> die "the stimulus line %S is malformed" line)
    (String.split_on_char '\n' text);
  match !last with Some n -> (List.rev !keys, n) | None -> die "the stimulus has no end line"

let engine_events ~image (keys, last) =
  let e = E.create ~tier:Full ~image () in
  let cycles = List.sort_uniq compare (List.map (fun (c, _, _) -> c) keys) in
  let held = ref (0L, 0) and batches = ref [] in
  let run_to c =
    let clocks = c - Rk86_clock.to_int (E.cycle e) in
    if clocks > 0 then batches := E.run e ~clocks () :: !batches
  in
  List.iter
    (fun c ->
      run_to c;
      List.iter
        (fun (at, port, value) ->
          if at = c then
            held := if port = "keys" then (value, snd !held) else (fst !held, Int64.to_int value))
        keys;
      E.apply e (Keys { keys = fst !held; modifiers = snd !held }))
    cycles;
  run_to last;
  let d = Observe.of_samples Rk86_observe.Bindings.top (E.header e) in
  let events =
    List.concat_map
      (fun b -> match Observe.decode d b with Ok (l, _) -> l | Error m -> die "the stream: %s" m)
      (List.rev !batches)
  in
  List.filter (function Events.Action _ -> false | _ -> true) (events @ Observe.close d)

let () =
  let stim, image, vcd =
    match Array.to_list Sys.argv with
    | [ _; "--stim"; s; "--image"; i; "--vcd"; v ] -> (s, i, v)
    | _ -> die "usage: stream_check --stim FILE --image FILE --vcd FILE"
  in
  let image = read image in
  let engine = engine_events ~image (stimulus (read stim)) in
  let trace = try Hwfrp_native.open_file vcd with e -> die "%s: %s" vcd (Printexc.to_string e) in
  let waveform =
    match Observe.run ~watch:Observe.Watch.monitor Rk86_observe.Bindings.top_verilator trace with
    | Ok c -> c.events
    | Error l -> die "%s" (String.concat "; " l)
  in
  let rec first k = function
    | x :: xs, y :: ys -> if x = y then first (k + 1) (xs, ys) else Some (k, Events.cycle x)
    | [], [] -> None
    | x :: _, [] | [], x :: _ -> Some (k, Events.cycle x)
  in
  match first 0 (engine, waveform) with
  | None ->
      Printf.printf "stream_check: %d events, the engine's and the waveform's are identical\n"
        (List.length engine)
  | Some (k, cycle) ->
      Printf.printf
        "stream_check: the engine gives %d events and the waveform %d, which differ from event %d \
         (clock %s)\n"
        (List.length engine) (List.length waveform) k (Rk86_clock.to_string cycle);
      exit 1
