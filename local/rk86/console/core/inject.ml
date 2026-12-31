module Clock = Rk86_clock
module Events = Rk86_stream.Events
module Session = Rk86_session.Session
module Stop = Rk86_session.Stop
module Keyboard = Rk86_spec.Keys

type key = { key : Keyboard.key; shift : bool; ctrl : bool }

let key ?(shift = false) ?(ctrl = false) name =
  match Keyboard.find name with
  | Some key -> { key; shift; ctrl }
  | None -> invalid_arg ("Inject.key: no key " ^ name)

let name k =
  let base =
    match k.key with
    | Matrix n -> Keyboard.matrix.(n / 8).(n mod 8)
    | Modifier m -> Keyboard.modifiers.(m)
  in
  (if k.ctrl then "ctrl+" else "") ^ (if k.shift then "shift+" else "") ^ base

(* the matrix word and the modifier bits (shift, ctrl, ruslat from bit 0) of a key with its own *)
let input k =
  let keys, mods =
    match k.key with Matrix n -> (Int64.shift_left 1L n, 0) | Modifier m -> (0L, 1 lsl m)
  in
  (keys, mods lor Bool.to_int k.shift lor (Bool.to_int k.ctrl lsl 1))

type policy = Monitor | Game

(* before [request], whose [Down] and [Up] are the ones meant where no type says which *)
type wait = Down | Up

type request =
  | Tap of key
  | Press of key
  | Release of key
  | Down of { physical : key; monitor : key option }
  | Up of key
  | Repeat of key
  | Reset
  | Load of { sha256 : string; entry : int }
  | Launch of key list
  | Start of key list
  | Policy of policy

type config = {
  boot : int;
  admit : int;
  mon : int;
  drain : int;
  scans : int;
  fallback : int;
  hold : int;
  game_on_launch : bool;
  releases : bool;
}

let ms n = n * 16_000

let default =
  {
    boot = ms 1000;
    admit = ms 5000;
    mon = ms 250;
    drain = ms 50;
    scans = 2;
    fallback = ms 100;
    hold = ms 70;
    game_on_launch = true;
    releases = false;
  }

type what =
  | Accepted of { key : string; by : int }
  | Late of { key : string; by : int }
  | Timeout of { key : string; wait : wait }
  | Dropped of { key : string; why : string }
  | Boot_failed of { dropped : int }
  | Stalled of { key : string }
  | Refused of string
  | Game_keys
  | Unmodelled of string

type note = { cycle : Clock.t; what : what }

let note_to_string { cycle; what } =
  let body =
    match what with
    | Accepted { key; by } -> Printf.sprintf "accepted %s at %04x" key by
    | Late { key; by } -> Printf.sprintf "late completion of %s at %04x" key by
    | Timeout { key; wait = Down } -> Printf.sprintf "%s not taken in time" key
    | Timeout { key; wait = Up } -> Printf.sprintf "%s not seen up in time" key
    | Dropped { key; why } -> Printf.sprintf "%s dropped: %s" key why
    | Boot_failed { dropped } -> Printf.sprintf "the monitor did not boot, %d keys dropped" dropped
    | Stalled { key } -> Printf.sprintf "no watched fetch since %s was released" key
    | Refused m -> "refused: " ^ m
    | Game_keys -> "the program started: game keys"
    | Unmodelled device ->
        let part =
          match device with
          | "crtc" -> "an 8275"
          | "ppi" -> "an 8255"
          | "dma" -> "an 8257"
          | _ -> "a ROM-disk"
        in
        Printf.sprintf "the program uses %s feature that is not modelled" part
  in
  Printf.sprintf "@%s %s" (Clock.to_string cycle) body

type out = { actions : Session.action list; notes : note list }

(* the watched addresses of Observe.Watch.monitor: entry_getc, the instruction after its wait loop,
   process_ruslat, the instruction after the F4 check, entry_putc *)
let getc, taken, ruslat_at, f4_at, putc =
  match Rk86_stream.Observe.Watch.monitor with
  | [ a; b; c; d; e ] -> (a, b, c, d, e)
  | _ -> failwith "Rk86 Inject: the watch set of the monitor"

let find name = (Option.get (Keyboard.find name) : Keyboard.key)
let f4 = find "f4"
let ruslat = find "ruslat"
let is_f4 k = k.key = f4
let is_ruslat k = k.key = ruslat
let urgent k = is_f4 k || is_ruslat k
let alone k = match k.key with Keyboard.Modifier (0 | 1) -> true | _ -> false

let completes k addr =
  if is_f4 k then addr = f4_at || addr = taken
  else if is_ruslat k then addr = ruslat_at
  else addr = taken

let late addr = addr = taken || addr = f4_at || addr = ruslat_at

type stage = Booting of Clock.t option | Boot_failed | Ready

type slot =
  | Idle
  | Pressed of { key : key; at : Clock.t; until : Clock.t }
  | Releasing of { key : key; at : Clock.t; clear : int; until : Clock.t }
  | Draining of { key : key; at : Clock.t; clear : int; stall : Clock.t option }

type source = Releasing | Synthetic

type held = {
  key : key;
  source : source;
  at : Clock.t;
  first : Clock.t option;  (** the clock of its first qualifying read *)
  deferred : bool;  (** a release that came before it *)
  expires : Clock.t option;  (** a synthetic press: the end of its hold window *)
}

type t = {
  config : config;
  policy : policy;
  held : held list;
  schedule : Session.Schedule.t;
  window_end : Clock.t;
  own_reset : Clock.t option;
  sent : int64 * int;
  stage : stage;
  slot : slot;
  queue : key list;
  head_since : Clock.t;
  armed : bool;
  launching : bool;
  emitted : Session.action option;
  notes : note list;
}

let create ?(config = default) () =
  {
    config;
    policy = Monitor;
    held = [];
    schedule = Session.Schedule.initial;
    window_end = Clock.of_int Session.reset_clocks;
    own_reset = Some Clock.zero;
    sent = (0L, 0);
    stage = Booting (Some (Clock.of_int Session.reset_clocks));
    slot = Idle;
    queue = [];
    head_since = Clock.zero;
    armed = false;
    launching = false;
    emitted = None;
    notes = [];
  }

let with_config t config = { t with config }
let note t ~now what = { t with notes = { cycle = now; what } :: t.notes }
let dropped t ~now why k = note t ~now (Dropped { key = name k; why })

let drop_all t ~now why =
  let pressed = match t.slot with Pressed { key; _ } -> [ key ] | _ -> [] in
  let keys = pressed @ List.map (fun h -> h.key) t.held @ t.queue in
  List.fold_left (fun t k -> dropped t ~now why k) t keys

(* nothing is pressed, held, queued or awaited; sent keys are still down *)
let dismissed t = { t with slot = Idle; queue = []; held = []; armed = false; launching = false }

(* and the engine has zeroed the keyboard, or is about to; a RESET starts the monitor again *)
let cleared t = { (dismissed t) with sent = (0L, 0); policy = Monitor }

let press t ~now = function
  | key :: rest ->
      {
        t with
        slot = Pressed { key; at = now; until = Clock.add_int now t.config.mon };
        queue = rest;
        head_since = now;
        armed = false;
      }
  | [] -> t

let on_getc t ~now = if t.stage = Ready && t.slot = Idle && t.armed then press t ~now t.queue else t
let ready t ~now = on_getc { t with stage = Ready; armed = true; head_since = now } ~now

let settle t =
  match t.slot with
  | Releasing { clear; _ } when clear >= t.config.scans -> { t with slot = Idle; armed = true }
  | _ -> t

(* the program a launch typed has started: its keys are read by the program, not the monitor *)
let start_game t ~now = note { (dismissed t) with policy = Game } ~now Game_keys

let accepted t ~now addr =
  match t.slot with
  | Pressed { key; _ } ->
      let t = note t ~now (Accepted { key = name key; by = addr }) in
      if t.launching && t.queue = [] then start_game t ~now
      else
        {
          t with
          slot = Releasing { key; at = now; clear = 0; until = Clock.add_int now t.config.mon };
        }
  | _ -> t

let fetch t ~now ~cycle addr =
  match (t.stage, t.slot) with
  | Booting (Some s), _ when addr = getc && Clock.O.(cycle >= s) -> ready t ~now
  | Boot_failed, _ when addr = getc -> ready t ~now
  | (Booting _ | Boot_failed), _ -> t
  | Ready, Idle -> if addr = getc then on_getc t ~now else t
  | Ready, Pressed { key; at; _ } ->
      if Clock.O.(cycle >= at) && completes key addr then accepted t ~now addr else t
  | Ready, Releasing _ -> t
  | Ready, Draining { key; at; clear; _ } ->
      let release t =
        settle
          { t with slot = Releasing { key; at; clear; until = Clock.add_int now t.config.mon } }
      in
      if late addr then
        let t = note (release t) ~now (Late { key = name key; by = addr }) in
        if t.launching && t.queue = [] then start_game t ~now else t
      else if (addr = getc || addr = putc) && Clock.O.(cycle >= at) then
        let t = { (release t) with launching = false } in
        if addr = getc then on_getc t ~now else t
      else t

(* a read of port B with all eight lines selected is the first of a scan *)
let scan t ~cycle ~pa ~data =
  let clear_row (key : key) =
    match key.key with Keyboard.Matrix n -> data land (1 lsl (n mod 8)) <> 0 | Modifier _ -> true
  in
  match t.slot with
  | Releasing r when Clock.O.(cycle >= r.at) && pa land 0xff = 0 && clear_row r.key ->
      Some { t with slot = Releasing { r with clear = r.clear + 1 } }
  | Draining r when Clock.O.(cycle >= r.at) && pa land 0xff = 0 && clear_row r.key ->
      Some { t with slot = Draining { r with clear = r.clear + 1 } }
  | _ -> None

(* a read of the keyboard that shows a held key down, for the first time *)
let qualifies h (e : Events.t) =
  match (e, h.key.key) with
  | Ppi { write = false; port = Some 1; data = Some d; pa = Some pa; _ }, Keyboard.Matrix n ->
      pa land (1 lsl (n / 8)) = 0 && d land (1 lsl (n mod 8)) = 0
  | Ppi { write = false; port = Some 2; data = Some d; _ }, Modifier m -> d land (1 lsl (5 + m)) = 0
  | _ -> false

let game_read t e =
  let cycle = Events.cycle e in
  let see h =
    if h.first = None && Clock.O.(cycle >= h.at) && qualifies h e then
      match h.source with
      | Releasing -> if h.deferred then None else Some { h with first = Some cycle }
      | Synthetic ->
          Some { h with first = Some cycle; expires = Some (Clock.add_int cycle t.config.hold) }
    else Some h
  in
  { t with held = List.filter_map see t.held }

let feed t ~now (e : Events.t) =
  match e with
  | Bus (Reset { cycle; _ }) ->
      if t.own_reset = Some cycle then { t with own_reset = None }
      else
        let t = drop_all t ~now "reset" in
        { (cleared t) with stage = Booting None }
  | Reset_release { cycle } -> { t with stage = Booting (Some cycle) }
  | Fetch { cycle; addr } -> if t.policy = Monitor then fetch t ~now ~cycle addr else t
  | Ppi { write = false; port = Some 1; data = Some data; pa = Some pa; cycle; _ } -> (
      match t.policy with
      | Game -> game_read t e
      | Monitor -> ( match scan t ~cycle ~pa ~data with Some t -> settle t | None -> t))
  | Ppi { write = false; port = Some 2; _ } when t.policy = Game -> game_read t e
  | _ -> t

(* deadlines *)
type deadline = Boot | Admit | Down_wait | Up_wait | Stall | Fallback of key | Hold_over of key

(* held until the host says otherwise *)
let awaits_release t h = t.config.releases && h.source = Releasing && not h.deferred

let deadlines t =
  let c = t.config in
  match t.policy with
  | Game ->
      List.concat_map
        (fun h ->
          match (h.first, h.expires) with
          | None, _ when awaits_release t h -> []
          | None, _ -> [ (Clock.add_int h.at c.fallback, Fallback h.key) ]
          | Some _, Some e -> [ (e, Hold_over h.key) ]
          | Some _, None -> [])
        t.held
  | Monitor -> (
      (match t.stage with Booting (Some s) -> [ (Clock.add_int s c.boot, Boot) ] | _ -> [])
      @ (if t.stage = Ready && t.queue <> [] then [ (Clock.add_int t.head_since c.admit, Admit) ]
         else [])
      @
      match t.slot with
      | Pressed { until; _ } -> [ (until, Down_wait) ]
      | Releasing { until; _ } -> [ (until, Up_wait) ]
      | Draining { stall = Some d; _ } -> [ (d, Stall) ]
      | Draining _ | Idle -> [])

let earliest t =
  List.fold_left
    (fun best (d, k) ->
      match best with Some (b, _) when Clock.O.(b <= d) -> best | _ -> Some (d, k))
    None (deadlines t)

let next_deadline t = Option.map fst (earliest t)

let expire t ~now =
  let rec go t =
    match earliest t with
    | Some (d, kind) when Clock.O.(d <= now) ->
        let t =
          match (kind, t.slot) with
          | Boot, _ ->
              let n = List.length t.queue in
              let t = drop_all t ~now "no boot" in
              note { (cleared t) with stage = Boot_failed } ~now (Boot_failed { dropped = n })
          | Admit, _ -> (
              match t.queue with
              | k :: rest ->
                  let t = dropped t ~now "no fresh poll of the monitor" k in
                  { t with queue = rest; head_since = now; launching = false }
              | [] -> t)
          | Down_wait, Pressed { key; _ } ->
              let t = note t ~now (Timeout { key = name key; wait = Down }) in
              {
                t with
                slot =
                  Draining
                    { key; at = now; clear = 0; stall = Some (Clock.add_int now t.config.drain) };
              }
          | Up_wait, Releasing { key; _ } ->
              let t = note t ~now (Timeout { key = name key; wait = Up }) in
              { t with slot = Idle; armed = true }
          | Stall, Draining ({ key; _ } as d) ->
              note
                { t with slot = Draining { d with stall = None } }
                ~now
                (Stalled { key = name key })
          | Fallback k, _ ->
              let t = note t ~now (Timeout { key = name k; wait = Down }) in
              { t with held = List.filter (fun h -> h.key <> k) t.held }
          | Hold_over k, _ -> { t with held = List.filter (fun h -> h.key <> k) t.held }
          | _ -> t
        in
        go t
    | _ -> t
  in
  go t

let enqueue t ~now k =
  if t.stage = Boot_failed then dropped t ~now "the monitor did not boot" k
  else if alone k then dropped t ~now "a modifier alone has no character" k
  else
    let rec insert = function x :: rest when urgent x -> x :: insert rest | rest -> k :: rest in
    let queue = if urgent k then insert t.queue else t.queue @ [ k ] in
    let head_changed = t.queue = [] || (urgent k && List.hd queue == k) in
    { t with queue; head_since = (if head_changed then now else t.head_since) }

let begin_window t ~now action =
  match Session.Schedule.admit t.schedule ~at:now action with
  | Error m -> note t ~now (Refused m)
  | Ok schedule ->
      let release = Option.get (Session.Schedule.release action ~at:now) in
      let t = drop_all t ~now "reset" in
      {
        (cleared t) with
        schedule;
        window_end = release;
        own_reset = Some now;
        stage = Booting (Some release);
        emitted = Some action;
      }

let held_of t k = List.find_opt (fun h -> h.key = k) t.held
let without t k = List.filter (fun h -> h.key <> k) t.held

let game_request t ~now = function
  | (Tap k | Press k) when Clock.O.(now <= t.window_end) -> dropped t ~now "RESET is held" k
  | Press k -> (
      match held_of t k with
      | Some ({ source = Synthetic; _ } as h) ->
          { t with held = { h with source = Releasing; expires = None } :: without t k }
      | Some ({ deferred = true; _ } as h) ->
          { t with held = { h with deferred = false; at = now } :: without t k }
      | Some _ -> t
      | None ->
          let h =
            {
              key = k;
              source = Releasing;
              at = now;
              first = None;
              deferred = false;
              expires = None;
            }
          in
          { t with held = h :: t.held })
  | Tap k -> (
      match held_of t k with
      | None ->
          let h =
            {
              key = k;
              source = Synthetic;
              at = now;
              first = None;
              deferred = false;
              expires = None;
            }
          in
          { t with held = h :: t.held }
      | Some ({ source = Synthetic; _ } as h) ->
          let h =
            match h.first with
            | None -> { h with at = now }
            | Some _ ->
                let e = Option.value h.expires ~default:Clock.zero in
                let again = Clock.add_int now t.config.hold in
                { h with expires = Some (if Clock.O.(e >= again) then e else again) }
          in
          { t with held = h :: without t k }
      | Some _ -> t)
  | Release k -> (
      match held_of t k with
      | Some ({ source = Releasing; first = None; _ } as h) ->
          let at = if t.config.releases then now else h.at in
          { t with held = { h with at; deferred = true } :: without t k }
      | Some { source = Releasing; _ } -> { t with held = without t k }
      | _ -> t)
  | Down _ | Up _ | Repeat _ | Reset | Load _ | Launch _ | Start _ | Policy _ -> t

let launch t ~now keys =
  let t = List.fold_left (fun t k -> enqueue t ~now k) t keys in
  { t with launching = t.config.game_on_launch && t.queue <> [] }

let rec request t ~now r =
  match r with
  | Down { physical; _ } when t.policy = Game -> request t ~now (Press physical)
  | Down { monitor; _ } -> Option.fold monitor ~none:t ~some:(enqueue t ~now)
  | Up k when t.policy = Game -> request t ~now (Release k)
  | Up _ -> t
  | Repeat k when t.policy = Game && held_of t k = None -> request t ~now (Press k)
  | Repeat _ -> t
  | Reset -> begin_window t ~now Session.Reset
  | Load { sha256; entry } -> begin_window t ~now (Session.Load { sha256; entry })
  | Launch keys -> ( match t.emitted with Some (Session.Load _) -> launch t ~now keys | _ -> t)
  | Start keys -> launch t ~now keys
  | Policy p when p = t.policy -> { t with launching = false }
  | Policy p ->
      let t = drop_all t ~now "the key policy changed" in
      let t = dismissed t in
      if p = Game then { t with policy = Game }
      else { t with policy = Monitor; stage = Ready; armed = true; head_since = now }
  | (Tap k | Press k) when t.policy = Monitor -> enqueue t ~now k
  | Release _ when t.policy = Monitor -> t
  | Tap _ | Press _ | Release _ -> game_request t ~now r

(* F4 and RUS/LAT go ahead of the poll, never over a key in flight *)
let pump t ~now =
  match t.queue with
  | k :: _ when urgent k && t.stage = Ready && t.slot = Idle -> press t ~now t.queue
  | _ -> t

let wanted t =
  match t.policy with
  | Monitor -> ( match t.slot with Pressed { key; _ } -> input key | _ -> (0L, 0))
  | Game ->
      List.fold_left
        (fun (k, m) h ->
          let k', m' = input h.key in
          (Int64.logor k k', m lor m'))
        (0L, 0) t.held

let step ?(final = false) t ~now ~events ~requests =
  if final then (t, { actions = []; notes = [] })
  else
    let t = { t with emitted = None; notes = [] } in
    let t = List.fold_left (fun t e -> feed t ~now e) t events in
    let t = expire t ~now in
    let t = List.fold_left (fun t r -> request t ~now r) t requests in
    let t = pump t ~now in
    let t =
      match t.emitted with
      | Some _ -> t
      | None -> (
          let keys, modifiers = wanted t in
          if (keys, modifiers) = t.sent then t
          else
            let action = Session.Keys { keys; modifiers } in
            match Session.Schedule.admit t.schedule ~at:now action with
            | Ok schedule -> { t with schedule; sent = (keys, modifiers); emitted = Some action }
            | Error m -> note t ~now (Refused m))
    in
    (t, { actions = Option.to_list t.emitted; notes = List.rev t.notes })

let advance t ~now = step t ~now ~events:[] ~requests:[]

let stop t =
  if t.policy = Game then
    if List.exists (fun h -> h.first = None && not (awaits_release t h)) t.held then
      Stop.of_list [ Ppi_read ]
    else Stop.none
  else if t.queue = [] && t.slot = Idle then Stop.none
  else
    let precise = match (t.slot, t.queue) with Releasing _, k :: _ -> urgent k | _ -> false in
    Stop.of_list (Watched_fetch :: (if precise then [ Ppi_read ] else []))

let sent t = t.sent
let queued t = List.length t.queue
let policy t = t.policy

let phase t =
  match (t.stage, t.slot) with
  | _ when t.policy = Game -> "game"
  | Booting _, _ -> "booting"
  | Boot_failed, _ -> "boot-failed"
  | Ready, Idle -> "idle"
  | Ready, Pressed _ -> "pressed"
  | Ready, Releasing _ -> "releasing"
  | Ready, Draining _ -> "draining"

let launch_keys entry =
  List.map
    (fun c -> key (String.make 1 c))
    (List.of_seq (String.to_seq ("G" ^ Printf.sprintf "%X" entry)))
  @ [ key "enter" ]
