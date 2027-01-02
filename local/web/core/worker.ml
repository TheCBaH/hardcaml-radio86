module Clock = Rk86_clock
module Bundle = Rk86_session.Bundle
module Inject = Rk86_console_core.Inject
module Keymap = Rk86_console_core.Keymap
module Pacer = Rk86_console_core.Pacer
module Decode = Rk86_session.Decode
module Samples = Rk86_stream.Samples
module Events = Rk86_stream.Events

module type Host = sig
  val backend : string
  val build : string
  val now_ms : unit -> float
  val post : Wire.t -> unit
  val defer : float -> (unit -> unit) -> unit
  val fetch : string -> ((string, string) result -> unit) -> unit
end

let status_ms = 250.
let trail_lines = 16
let font = "roms/sgr.bin"

(* The pane's event list keeps the newest few of each source, so that a busy one cannot push the others
   out: the CPU's events and the bus's, the PPI's, the CRTC's frames and row fills, the DMA's handshake,
   and the actions of the session. The scan of every character is not listed. *)
let sources = [| ("CPU", 9); ("bus", 8); ("PPI", 4); ("CRTC", 4); ("DMA", 4); ("act", 3) |]

let source : Events.t -> int option = function
  | Cpu _ -> Some 0
  | Bus _ -> Some 1
  | Ppi _ -> Some 2
  | Crtc (Frame _ | Fill _ | Underrun _) -> Some 3
  | Dma _ -> Some 4
  | Action _ -> Some 5
  | Crtc (Scan _) | Fetch _ | Reset_release _ | Unsupported _ -> None

let rec take n = function x :: rest when n > 0 -> x :: take (n - 1) rest | _ -> []

let trail_line : Events.t -> string option = function
  | Cpu { ev = Instr (Instruction i); _ } ->
      let pc = match i.pc with Some a -> Printf.sprintf "%04X" a | None -> "????" in
      Some
        (Printf.sprintf "%s  %s  %s" pc
           (I8080_core.Events.bytes_text i.bytes)
           (Option.value i.text ~default:"?"))
  | _ -> None

(* the keys that tap a text, and whether every character has one *)
let typed text =
  let key = function '\n' -> Some (Inject.key "enter") | c -> Keymap.key_of_char (Char.code c) in
  let keys = List.map key (List.of_seq (String.to_seq text)) in
  (List.filter_map Fun.id keys, List.for_all Option.is_some keys)

module Make (E : Rk86_session.Engine.S) (H : Host) = struct
  module Loop = Rk86_console_core.Loop.Make (E)

  (* the round of the command, which the controller does not hand back *)
  let last : Loop.batch option ref = ref None

  module Controller = Debug.Make (struct
    type t = Loop.t
    type batch = Loop.batch

    let also = Loop.also
    let set_breaks = Loop.set_breaks

    let round ?limit l =
      let b = Loop.round ?limit l in
      last := Some b;
      b

    let hits (b : batch) = b.hits
    let clocks (b : batch) = b.clocks
  end)

  type mode =
    | Live  (** The [Console] tier, running. *)
    | Held  (** The [Full] tier, with no command under way. *)
    | Running  (** A [Run] under way. *)
    | Stepping  (** A [Step] under way. *)
    | Failed  (** After an exception: nothing runs, and only the log is of use. *)

  type session = {
    loop : Loop.t;
    live : bool;
    on_round : live:bool -> unit;
    pacer : Pacer.t;
    delay : float ref;  (** what the pacer asks before the next round *)
    debug : Debug.t;
    mutable mode : mode;
    mutable entering : Clock.t option;
        (** The step under way enters the debugger: the clock its budget ends at. *)
    mutable scheduled : bool;  (** A turn waits to run. *)
    mutable trail : string list;  (** Newest first. *)
    events : Events.t list array;  (** Newest first, for each of the {!sources}. *)
    mutable keys : Web_keys.t;
    mutable status_due : float;
    mutable shown : Inject.policy;  (** of the last status *)
  }

  type t = { live : bool; on_round : live:bool -> unit; mutable session : session option }

  let create ?(live = false) ?(on_round = fun ~live:_ -> ()) () = { live; on_round; session = None }
  let send m = H.post (Protocol.from_worker_wire m)
  let error text = send (Error text)

  let status s =
    s.shown <- Inject.policy (Loop.inject s.loop);
    s.status_due <- H.now_ms () +. status_ms;
    let rate = float_of_int (Pacer.percent s.pacer) /. 100. in
    let state =
      match s.mode with
      | Live | Running -> `Running
      | Held -> `Paused
      | Stepping -> `Stepping
      | Failed -> `Failed
    in
    send
      (Status { cycle = Loop.cycle s.loop; rate; tier = Loop.tier s.loop; policy = s.shown; state })

  (* the lines of the events kept, in the order of their clocks and labelled with their source *)
  let listing s =
    let labelled i e =
      Option.map
        (fun t -> (Events.cycle e, Printf.sprintf "%-4s %s" (fst sources.(i)) t))
        (Events.to_text e)
    in
    let all =
      List.concat
        (List.init (Array.length sources) (fun i ->
             List.filter_map (labelled i) (List.rev s.events.(i))))
    in
    List.map snd (List.stable_sort (fun (a, _) (b, _) -> Clock.compare a b) all)

  let debug_state s report =
    let snapshot = Decode.snapshot (Loop.decoder s.loop) in
    let events = listing s in
    send
      (Debug_state { snapshot; trail = List.rev s.trail; events; report; clock = Loop.cycle s.loop })

  (* what the pane lists of a round: its instructions and its events *)
  let remember s (batch : Loop.batch) =
    s.trail <- take trail_lines (List.rev_append (List.filter_map trail_line batch.events) s.trail);
    List.iter
      (fun e -> Option.iter (fun i -> s.events.(i) <- e :: s.events.(i)) (source e))
      batch.events;
    Array.iteri (fun i l -> s.events.(i) <- take (snd sources.(i)) l) s.events

  let forget s =
    s.trail <- [];
    Array.fill s.events 0 (Array.length s.events) []

  let frames s =
    (match (Loop.take_fresh s.loop, Loop.frame_clock s.loop) with
    | Some cells, Some clock -> send (Protocol.frame ~clock cells)
    | _ -> ());
    List.iter (fun n -> send (Note (Inject.note_to_string n))) (Loop.take_notes s.loop)

  let anchor s = Pacer.set_speed s.pacer ~cycle:(Loop.cycle s.loop) (Pacer.speed s.pacer)

  (* The command under way has ended. A step that enters the debugger goes on until an instruction is
     in the trail: the fetch of the next closes it, so that takes two. *)
  let stopped s (report : Debug.stop_report) =
    let left =
      match s.entering with Some until -> Clock.diff until (Loop.cycle s.loop) | None -> 0
    in
    match (s.entering, report) with
    | Some _, Target hits when s.trail = [] && left > 0 && not (Rk86_session.Stop.mem hits Break) ->
        Debug.start s.debug (Step (Instr, Some left))
    | entering, _ ->
        (* the budget to report is the whole step's, not what was left of it *)
        let report : Debug.stop_report =
          match (entering, report) with
          | Some _, Exhausted _ -> Exhausted { budget = Debug.step_budget }
          | _ -> report
        in
        s.entering <- None;
        s.mode <- Held;
        status s;
        debug_state s (Some report)

  (* a round of the machine: free, or for the command under way *)
  let round s =
    Loop.set_slice s.loop (Pacer.slice s.pacer);
    s.delay := 0.;
    let paced ~clocks ~ms = Pacer.after_round s.pacer ~cycle:(Loop.cycle s.loop) ~clocks ~ms in
    let ended =
      match s.mode with
      | Live ->
          (if s.live then
             let { Loop.clocks; ms; hits = _ } : Loop.live_batch = Loop.live_round s.loop in
             paced ~clocks ~ms
           else
             let b : Loop.batch = Loop.round s.loop in
             paced ~clocks:b.clocks ~ms:b.ms);
          s.on_round ~live:s.live;
          None
      | _ ->
          last := None;
          let ended =
            match Controller.turn s.debug s.loop with `More -> None | `Stopped r -> Some r
          in
          Option.iter
            (fun (b : Loop.batch) ->
              remember s b;
              paced ~clocks:b.clocks ~ms:b.ms)
            !last;
          ended
    in
    frames s;
    match ended with
    | Some report -> stopped s report
    | None ->
        if H.now_ms () >= s.status_due || Inject.policy (Loop.inject s.loop) <> s.shown then
          status s

  let turn s = match s.mode with Held | Failed -> () | Live | Running | Stepping -> round s

  let fail s e =
    s.mode <- Failed;
    error ("the machine stopped: " ^ Printexc.to_string e);
    status s

  let rec run s =
    s.scheduled <- false;
    match turn s with
    | () -> ( match s.mode with Held | Failed -> () | _ -> schedule s !(s.delay))
    | exception e -> fail s e

  and schedule s ms =
    if not s.scheduled then begin
      s.scheduled <- true;
      H.defer ms (fun () -> run s)
    end

  let start ~live ~on_round =
    let config = { Inject.default with releases = true } in
    let loop = Loop.create ~config ~now_ms:H.now_ms () in
    let delay = ref 0. in
    let pacer =
      Pacer.create ~now:H.now_ms ~sleep:(fun ms -> delay := ms) ~cycle:(Loop.cycle loop) ()
    in
    {
      loop;
      live;
      on_round;
      pacer;
      delay;
      debug = Debug.create ();
      mode = Live;
      entering = None;
      scheduled = false;
      trail = [];
      events = Array.make (Array.length sources) [];
      keys = Web_keys.empty;
      status_due = 0.;
      shown = Monitor;
    }

  (* the machine changes its tier where it is; into [Full] it then steps until the pane has an
     instruction to show *)
  let switch s (tier : Samples.tier) =
    match Loop.set_tier s.loop tier with
    | Error m ->
        error ("switching the tier: " ^ m);
        status s
    | Ok () ->
        forget s;
        anchor s;
        (match tier with
        | Full ->
            s.entering <- Some (Clock.add_int (Loop.cycle s.loop) Debug.step_budget);
            Debug.start s.debug (Step (Instr, None));
            s.mode <- Stepping
        | Console ->
            s.entering <- None;
            Loop.also s.loop Rk86_session.Stop.none;
            s.mode <- Live);
        status s;
        schedule s 0.

  (* the page wants the debugger on or off *)
  let debugger s on =
    match s.mode with
    | Failed -> ()
    | Live -> if on then switch s Full
    | Held when on -> debug_state s None
    | Running | Stepping | Held -> if not on then switch s Console

  let command s (c : Debug.command) =
    match (s.mode, c) with
    | Failed, _ -> ()
    | Live, _ -> error "the debugger is off"
    | Held, Pause -> ()
    | (Running | Stepping), Pause -> Debug.start s.debug Pause
    | (Held | Running | Stepping), (Run _ | Step _) ->
        (match s.mode with Held -> anchor s | _ -> ());
        s.entering <- None;
        Debug.start s.debug c;
        s.mode <- (match c with Run _ -> Running | _ -> Stepping);
        status s;
        schedule s 0.

  let glyphs () =
    H.fetch font (fun file ->
        match Result.bind file Glyph_atlas.of_font with
        | Ok atlas -> send (Glyphs atlas)
        | Error m ->
            send (Note ("no font: " ^ m));
            send (Glyphs Glyph_atlas.unicode))

  (* the machine goes on while the file comes *)
  let load s (tape : Tapes.t) =
    H.fetch tape.path (fun file ->
        match (s.mode, Result.bind file (Tapes.read tape)) with
        | Failed, _ -> ()
        | _, Ok t -> (
            match Loop.load s.loop ~image:(Rk86_spec.Tape.image t) ~entry:t.start with
            | (_ : string) -> send (Note ("loading " ^ tape.name))
            | exception e -> fail s e)
        | _, Error m -> error ("load " ^ tape.name ^ ": " ^ m))

  let export s =
    match Bundle.make (Loop.session s.loop) ~images:(Loop.images s.loop) with
    | Error m -> error ("export: " ^ m)
    | Ok bundle ->
        let name = "rk86-session-" ^ Clock.to_string (Loop.stop_clock s.loop) ^ ".tar" in
        send (Bundle { name; bytes = Bytes.of_string (Tar.write (Bundle.entries bundle)) })

  let handle s (message : Protocol.to_worker) =
    let request = Loop.request s.loop in
    let requests (keys, rs) =
      s.keys <- keys;
      List.iter request rs
    in
    let ack id = send (Ack { id }) in
    match message with
    | Hello _ -> error "already started"
    | Key { id; down; code; key; ctrl; shift = _ } ->
        (if not down then requests (Web_keys.up s.keys ~code)
         else
           match Web_keys.map ~code ~key ~ctrl with
           | Some (physical, monitor) -> requests (Web_keys.down s.keys ~code ~physical ~monitor)
           | None -> ());
        ack id
    | Blur { id } ->
        requests (Web_keys.blur s.keys);
        ack id
    | Type { id; text } ->
        let keys, all = typed text in
        List.iter (fun k -> request (Tap k)) keys;
        ack id;
        if not all then send (Note "some characters have no key")
    | Reset { id } ->
        request Reset;
        ack id
    | Load { id; tape } -> (
        ack id;
        match Tapes.find tape with Some tape -> load s tape | None -> error ("no tape " ^ tape))
    | Set_policy p -> request (Policy p)
    | Speed v ->
        let speed : Pacer.speed = match v with `Max -> Max | `Real -> Real in
        Pacer.set_speed s.pacer ~cycle:(Loop.cycle s.loop) speed
    | Export { id } ->
        ack id;
        export s
    | Debug on -> debugger s on
    | Pause -> command s Pause
    | Run { budget } -> command s (Run budget)
    | Step { kind; budget } -> command s (Step (kind, budget))
    | Break { addr; on } -> Debug.set_break s.debug addr on
    | Mem { addr; len; view } ->
        send (Protocol.mem_data ~addr ~view (Loop.mem s.loop view ~addr ~len))

  (* a failed machine only gives its log *)
  let dispatch s (message : Protocol.to_worker) =
    match (s.mode, message) with
    | Failed, (Export _ | Hello _) | (Live | Held | Running | Stepping), _ -> (
        try handle s message with e -> fail s e)
    | Failed, _ -> error "the machine has stopped: Reset starts it again"

  let receive t wire =
    match (Protocol.to_worker_of_wire wire, t.session) with
    | Error m, _ -> error m
    | Ok (Hello { version }), None when version = Protocol.version ->
        let s = start ~live:t.live ~on_round:t.on_round in
        t.session <- Some s;
        send (Ready { version; build = H.build; backend = H.backend });
        status s;
        glyphs ();
        schedule s 0.
    | Ok (Hello { version }), None -> error ("the page speaks " ^ version)
    | Ok _, None -> error "no hello yet"
    | Ok m, Some s -> dispatch s m
end
