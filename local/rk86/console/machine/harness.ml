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
  type t = {
    e : E.t;
    d : Decode.t;
    mutable inj : Inject.t;
    mutable events : Events.t list;  (** newest first *)
    mutable records : Analysis.record list;
    mutable notes : Inject.note list;
    mutable lines : Session.line list;
    mutable pending : Inject.request list;
    mutable scripted : (int * Inject.request) list;  (** by clock *)
    mutable taken_bytes : (int * int) list;  (** at each fetch of [taken]: its clock, 7609 *)
    mutable batch_records : Analysis.record list;  (** of the last batch *)
    mutable on_batch : t -> Events.t list -> unit;
  }

  let create ?(tier = Samples.Full) ?(watch = Rk86_observe.Observe.Watch.monitor) ?config
      ?(image = "") ?(images = Rk86_engine_fixture.Fixture.images) () =
    let e = E.create ~tier ~watch ~images ~image () in
    {
      e;
      d = Decode.create ~image ~resolve:images (E.header e);
      inj = Inject.create ?config ();
      events = [];
      records = [];
      notes = [];
      lines = [];
      pending = [];
      scripted = [];
      taken_bytes = [];
      batch_records = [];
      on_batch = (fun _ _ -> ());
    }

  let cycle t = E.cycle t.e
  let phase t = Inject.phase t.inj
  let configure t config = t.inj <- Inject.with_config t.inj config
  let request t r = t.pending <- t.pending @ [ r ]

  let script t ~at r =
    t.scripted <- List.stable_sort (fun (a, _) (b, _) -> compare a b) (t.scripted @ [ (at, r) ])

  let type_text t s = List.iter (fun k -> request t (Inject.Tap k)) (text s)

  (* one batch and one boundary; the events of the batch *)
  let advance ?(slice = 250_000) ?(also = Stop.none) t =
    let now = cycle t in
    let clocks =
      let cap = function Some d -> max 1 (min slice (d - now)) | None -> slice in
      cap
        (List.fold_left
           (fun m d ->
             match (m, d) with Some a, Some b -> Some (min a b) | None, x | x, None -> x)
           (Inject.next_deadline t.inj)
           [ (match t.scripted with (c, _) :: _ -> Some c | [] -> None) ])
    in
    let stop =
      let i = Inject.stop t.inj in
      Stop.of_list
        (List.filter (fun k -> Stop.mem i k || Stop.mem also k) [ Stop.Watched_fetch; Ppi_read ])
    in
    let batch = E.run t.e ~clocks ~stop () in
    let out =
      match Decode.batch t.d batch with Ok o -> o | Error m -> failwith ("decode: " ^ m)
    in
    t.events <- List.rev_append out.events t.events;
    t.records <- List.rev_append out.records t.records;
    t.batch_records <- out.records;
    List.iter
      (function
        | Events.Fetch { cycle; addr } when addr = taken ->
            let b = Monitor.byte (Analysis.monitor (Decode.analysis t.d)) 0x7609 in
            t.taken_bytes <- (cycle, Option.value b ~default:(-1)) :: t.taken_bytes
        | _ -> ())
      out.events;
    let now = cycle t in
    t.on_batch t out.events;
    let due, later = List.partition (fun (c, _) -> c <= now) t.scripted in
    t.scripted <- later;
    let requests = t.pending @ List.map snd due in
    t.pending <- [];
    let inj, o = Inject.step t.inj ~now ~events:out.events ~requests in
    t.inj <- inj;
    t.notes <- t.notes @ o.notes;
    List.iter
      (fun a ->
        t.lines <- { Session.cycle = now; action = a } :: t.lines;
        E.apply t.e a)
      o.actions;
    out.events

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
      (function Events.Fetch { cycle; addr = a } when a = addr -> Some cycle | _ -> None)
      (events t)

  let notes t = t.notes

  let accepted t =
    List.filter_map
      (fun (n : Inject.note) ->
        match n.what with Accepted { key; by } -> Some (n.cycle, key, by) | _ -> None)
      t.notes

  let actions t = List.rev t.lines

  (* the first Keys action that presses something, per press *)
  let presses t =
    List.filter_map
      (function
        | { Session.cycle; action = Keys { keys; modifiers } } when keys <> 0L || modifiers <> 0 ->
            Some cycle
        | _ -> None)
      (actions t)

  let taken_bytes t = List.rev t.taken_bytes
  let monitor t = Analysis.monitor (Decode.analysis t.d)
  let byte t a = Monitor.byte (monitor t) a

  let lines_typed t =
    List.filter_map
      (function Analysis.Monitor (Line { text; _ }) -> Some text | _ -> None)
      (records t)

  let ruslat_changes t =
    List.filter_map
      (function Analysis.Monitor (Ruslat { cycle; _ }) -> Some cycle | _ -> None)
      (records t)

  let timeouts t =
    List.filter
      (fun (n : Inject.note) -> match n.what with Timeout _ -> true | _ -> false)
      t.notes
end

module Cyclesim = Make (Rk86_engine.Cyclesim_engine)
