(* The injector over an engine, as the console's loop runs them: each batch stops where the injector
   asks, never past its next deadline or the next scripted request, and is decoded before the
   injector sees it. *)
module Events = Rk86_observe.Events
module Samples = Rk86_observe.Samples
module Analysis = Rk86_observe.Analysis
module Monitor = Rk86_observe.Monitor
module Session = Rk86_engine.Session
module Stop = Rk86_engine.Stop
module Decode = Rk86_engine.Decode
module Clock = Rk86_clock
open Rk86_console_lib

let getc, taken, ruslat_at, f4_at, putc =
  match Rk86_observe.Observe.Watch.monitor with
  | [ a; b; c; d; e ] -> (a, b, c, d, e)
  | _ -> failwith "the watch set of the monitor"

let label name = Option.get (Rk86_observe.Labels.address name)

(* the keys of a text: letters, digits and punctuation by name, a newline as enter *)
let text s =
  List.init (String.length s) (fun i ->
      match s.[i] with
      | '\n' -> Inject.key "enter"
      | ' ' -> Inject.key "space"
      | c -> Inject.key (String.make 1 (Char.uppercase_ascii c)))

module Make (E : Rk86_engine.Engine.S) = struct
  module L = Loop.Make (E)

  type t = {
    l : L.t;
    mutable events : Events.t list;  (** newest first *)
    mutable records : Analysis.record list;
    mutable taken_bytes : (int * int) list;  (** at each fetch of [taken]: its clock, 7609 *)
    mutable batch_records : Analysis.record list;  (** of the last batch *)
  }

  let create ?(tier = Samples.Full) ?(watch = Rk86_observe.Observe.Watch.monitor) ?config
      ?(image = "") ?(images = Rk86_engine_fixture.Fixture.images) () =
    {
      l = L.create ~tier ~watch ?config ~image ~images ~slice:250_000 ~adaptive:false ();
      events = [];
      records = [];
      taken_bytes = [];
      batch_records = [];
    }

  let loop t = t.l
  let cycle t = Clock.to_int (L.cycle t.l)
  let inject t = L.inject t.l
  let phase t = Inject.phase (inject t)
  let configure t config = L.configure t.l config
  let request t r = L.request t.l r
  let script t ~at r = L.script t.l ~at:(Clock.of_int at) (Request r)
  let type_text t s = List.iter (fun k -> request t (Inject.Tap k)) (text s)

  (* one batch and one boundary; the events of the batch *)
  let advance ?(slice = 250_000) ?(also = Stop.none) t =
    L.set_slice t.l slice;
    L.also t.l also;
    let b = L.round t.l in
    t.events <- List.rev_append b.events t.events;
    t.records <- List.rev_append b.records t.records;
    t.batch_records <- b.records;
    List.iter
      (function
        | Events.Fetch { cycle; addr } when addr = taken ->
            let byte = Monitor.byte (Analysis.monitor (Decode.analysis (L.decoder t.l))) 0x7609 in
            t.taken_bytes <- (Clock.to_int cycle, Option.value byte ~default:(-1)) :: t.taken_bytes
        | _ -> ())
      b.events;
    b.events

  let run_until ?(limit = 20_000_000) ?slice ?also t pred =
    let stop_at = cycle t + limit in
    while not (pred t) do
      if cycle t >= stop_at then failwith (Printf.sprintf "run_until: no result by %d" stop_at);
      ignore (advance ?slice ?also t)
    done

  let run_for ?slice ?also t clocks =
    let until = cycle t + clocks in
    while cycle t < until do
      ignore (advance ?slice ?also t)
    done

  let events t = List.rev t.events
  let records t = List.rev t.records

  let fetches t addr =
    List.filter_map
      (function
        | Events.Fetch { cycle; addr = a } when a = addr -> Some (Clock.to_int cycle) | _ -> None)
      (events t)

  let notes t = L.notes t.l

  let accepted t =
    List.filter_map
      (fun (n : Inject.note) ->
        match n.what with Accepted { key; by } -> Some (Clock.to_int n.cycle, key, by) | _ -> None)
      (notes t)

  let actions t = L.lines t.l

  (* the first Keys action that presses something, per press *)
  let presses t =
    List.filter_map
      (function
        | { Session.cycle; action = Keys { keys; modifiers } } when keys <> 0L || modifiers <> 0 ->
            Some (Clock.to_int cycle)
        | _ -> None)
      (actions t)

  let taken_bytes t = List.rev t.taken_bytes
  let monitor t = Analysis.monitor (Decode.analysis (L.decoder t.l))
  let byte t a = Monitor.byte (monitor t) a

  let lines_typed t =
    List.filter_map
      (function Analysis.Monitor (Line { text; _ }) -> Some text | _ -> None)
      (records t)

  let ruslat_changes t =
    List.filter_map
      (function Analysis.Monitor (Ruslat { cycle; _ }) -> Some (Clock.to_int cycle) | _ -> None)
      (records t)

  let timeouts t =
    List.filter
      (fun (n : Inject.note) -> match n.what with Timeout _ -> true | _ -> false)
      (notes t)
end

module Cyclesim = Make (Rk86_engine.Cyclesim_engine)
