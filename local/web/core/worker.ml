module Clock = Rk86_clock
module Bundle = Rk86_session.Bundle
module Inject = Rk86_console_core.Inject
module Keymap = Rk86_console_core.Keymap
module Pacer = Rk86_console_core.Pacer

module type Host = sig
  val backend : string
  val build : string
  val now_ms : unit -> float
  val post : Wire.t -> unit
  val defer : float -> (unit -> unit) -> unit
  val fetch : string -> ((string, string) result -> unit) -> unit
end

let status_ms = 250.
let font = "roms/sgr.bin"

(* the keys that tap a text, and whether every character has one *)
let typed text =
  let key = function '\n' -> Some (Inject.key "enter") | c -> Keymap.key_of_char (Char.code c) in
  let keys = List.map key (List.of_seq (String.to_seq text)) in
  (List.filter_map Fun.id keys, List.for_all Option.is_some keys)

module Make (E : Rk86_session.Engine.S) (H : Host) = struct
  module Loop = Rk86_console_core.Loop.Make (E)

  type session = {
    loop : Loop.t;
    pacer : Pacer.t;
    delay : float ref;  (** what the pacer asks before the next round *)
    mutable keys : Web_keys.t;
    mutable status_due : float;
    mutable shown : Inject.policy;  (** of the last status *)
  }

  type t = { mutable session : session option }

  let create () = { session = None }
  let send m = H.post (Protocol.from_worker_wire m)
  let error text = send (Error text)

  let status s =
    s.shown <- Inject.policy (Loop.inject s.loop);
    s.status_due <- H.now_ms () +. status_ms;
    let rate = float_of_int (Pacer.percent s.pacer) /. 100. in
    send
      (Status
         { cycle = Loop.cycle s.loop; rate; tier = Console; policy = s.shown; state = `Running })

  let turn s =
    Loop.set_slice s.loop (Pacer.slice s.pacer);
    let batch = Loop.round s.loop in
    (match (Loop.take_fresh s.loop, Loop.frame_clock s.loop) with
    | Some cells, Some clock -> send (Protocol.frame ~clock cells)
    | _ -> ());
    List.iter (fun n -> send (Note (Inject.note_to_string n))) (Loop.take_notes s.loop);
    s.delay := 0.;
    Pacer.after_round s.pacer ~cycle:(Loop.cycle s.loop) ~clocks:batch.clocks ~ms:batch.ms;
    if H.now_ms () >= s.status_due || Inject.policy (Loop.inject s.loop) <> s.shown then status s

  let rec run s =
    match turn s with
    | () -> H.defer !(s.delay) (fun () -> run s)
    | exception e -> error ("the machine stopped: " ^ Printexc.to_string e)

  let start () =
    let loop = Loop.create ~now_ms:H.now_ms () in
    let delay = ref 0. in
    let pacer =
      Pacer.create ~now:H.now_ms ~sleep:(fun ms -> delay := ms) ~cycle:(Loop.cycle loop) ()
    in
    { loop; pacer; delay; keys = Web_keys.empty; status_due = 0.; shown = Monitor }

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
        match Result.bind file (Tapes.read tape) with
        | Ok t ->
            ignore (Loop.load s.loop ~image:(Rk86_spec.Tape.image t) ~entry:t.start);
            send (Note ("loading " ^ tape.name))
        | Error m -> error ("load " ^ tape.name ^ ": " ^ m))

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
    let ack id = send (Ack { id; queued = false }) in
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

  let receive t wire =
    match (Protocol.to_worker_of_wire wire, t.session) with
    | Error m, _ -> error m
    | Ok (Hello { version }), None when version = Protocol.version ->
        let s = start () in
        t.session <- Some s;
        send (Ready { version; build = H.build; backend = H.backend });
        status s;
        glyphs ();
        H.defer 0. (fun () -> run s)
    | Ok (Hello { version }), None -> error ("the page speaks " ^ version)
    | Ok _, None -> error "no hello yet"
    | Ok m, Some s -> handle s m
end
