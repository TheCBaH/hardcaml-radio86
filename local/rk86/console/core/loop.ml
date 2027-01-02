module Clock = Rk86_clock
module Events = Rk86_stream.Events
module Analysis = Rk86_stream.Analysis
module Samples = Rk86_stream.Samples
module Session = Rk86_session.Session
module Stop = Rk86_session.Stop
module Decode = Rk86_session.Decode

type item = Request of Inject.request | Action of Session.action
type mem_view = Physical | Cpu
type mem_byte = Byte of int | Io | Unavailable

(* what the bus answers for an address, with the bytes of the RAM and of the ROM at hand *)
let physical_byte ~ram ~rom a =
  if a < 0x8000 then ram a else if a >= 0xf800 then rom (a - 0xf800) else Unavailable

let cpu_byte ~ram ~rom ~shadowed a =
  if a >= 0xf000 then rom (a land 0x7ff)
  else if a >= 0x8000 then Io
  else if a >= 0x1000 then ram a
  else
    match shadowed with
    | Some true -> rom (a land 0x7ff)
    | Some false -> ram a
    | None -> Unavailable

let min_slice = 1_000
let max_slice = 4_000_000

module Make (E : Rk86_session.Engine.S) = struct
  type t = {
    mutable e : E.t;
    mutable d : Decode.t;
    mutable tier : Samples.tier;
    watch : int list;
    initial : string;
    images : sha256:string -> string;
    loaded : (string, string) Hashtbl.t;
    mutable inj : Inject.t;
    mutable slice : int;
    adaptive : bool;
    budget_ms : float;
    now_ms : unit -> float;
    mutable also : Stop.t;
    mutable breaks : int list;  (** sorted *)
    mutable frozen : bool;
    mutable pending : Inject.request list;  (** oldest first *)
    mutable scripted : (Clock.t * item) list;  (** by clock *)
    mutable lines : Session.line list;  (** newest first *)
    mutable notes : Inject.note list;  (** newest first *)
    mutable untaken : Inject.note list;  (** newest first *)
    mutable unmodelled : int;  (** the devices noted since the last RESET *)
    mutable cells : (Clock.t * Cells.t) option;  (** with the end clock of its field *)
    mutable fresh : bool;
    mutable frames : int;
    mutable still : int;
  }

  type batch = {
    events : Events.t list;
    records : Analysis.record list;
    clocks : int;
    ms : float;
    hits : Stop.t;
  }

  type live_batch = { clocks : int; ms : float; hits : Stop.t }

  let create ?(tier = Samples.Console) ?(watch = Rk86_stream.Observe.Watch.monitor) ?config
      ?(image = "") ?(images = Rk86_session.Engine.no_images) ?(slice = 160_000) ?(adaptive = true)
      ?(budget_ms = 10.) ~now_ms () =
    let loaded = Hashtbl.create 4 in
    let images ~sha256 =
      match Hashtbl.find_opt loaded sha256 with Some c -> c | None -> images ~sha256
    in
    let e = E.create ~tier ~watch ~images ~image () in
    {
      e;
      d = Decode.create ~image ~resolve:images (E.header e);
      tier;
      watch;
      initial = image;
      images;
      loaded;
      inj = Inject.create ?config ();
      slice;
      adaptive;
      budget_ms;
      now_ms;
      also = Stop.none;
      breaks = [];
      frozen = false;
      pending = [];
      scripted = [];
      lines = [];
      notes = [];
      untaken = [];
      unmodelled = 0;
      cells = None;
      fresh = false;
      frames = 0;
      still = 0;
    }

  let cycle t = E.cycle t.e
  let inject t = t.inj
  let configure t config = t.inj <- Inject.with_config t.inj config
  let slice t = t.slice
  let set_slice t s = t.slice <- max 1 s
  let also t s = t.also <- s
  let request t r = t.pending <- t.pending @ [ r ]

  let load t ~image ~entry =
    let sha256 = Session.digest image in
    Hashtbl.replace t.loaded sha256 image;
    request t (Load { sha256; entry });
    request t (Launch (Inject.launch_keys entry));
    sha256

  let script t ~at item =
    t.scripted <-
      List.stable_sort (fun (a, _) (b, _) -> Clock.compare a b) (t.scripted @ [ (at, item) ])

  let apply t ~now action =
    t.lines <- { Session.cycle = now; action } :: t.lines;
    E.apply t.e action

  let add_notes t notes =
    t.notes <- List.rev_append notes t.notes;
    t.untaken <- List.rev_append notes t.untaken

  (* one note for each device, however often its strobe comes *)
  let note_unmodelled t events =
    List.iter
      (function
        | Events.Reset_release _ -> t.unmodelled <- 0
        | Events.Unsupported { cycle; devices } ->
            let fresh = devices land lnot t.unmodelled in
            if fresh <> 0 then begin
              t.unmodelled <- t.unmodelled lor fresh;
              add_notes t
                (List.map
                   (fun d -> { Inject.cycle; what = Unmodelled d })
                   (Events.device_names fresh))
            end
        | _ -> ())
      events

  (* the boundary at [now]: scripted items and requests that are due, with the batch's events *)
  let deliver t ~now ~final ~events ~polled =
    let due, later = List.partition (fun (c, _) -> Clock.O.(c <= now)) t.scripted in
    t.scripted <- later;
    let due = List.map snd due in
    let requests =
      t.pending @ polled @ List.filter_map (function Request r -> Some r | Action _ -> None) due
    in
    t.pending <- [];
    List.iter
      (function
        | Action (Checkpoint _ as a) -> apply t ~now a
        | Action a when not final -> apply t ~now a
        | _ -> ())
      due;
    let inj, o = Inject.step ~final t.inj ~now ~events ~requests:(if final then [] else requests) in
    t.inj <- inj;
    add_notes t o.notes;
    List.iter (apply t ~now) o.actions

  let bound t ~stop_at =
    let now = cycle t in
    let b = match stop_at with Some s -> Clock.capped s now ~cap:t.slice | None -> t.slice in
    let b =
      match Inject.next_deadline t.inj with Some d -> Clock.capped d now ~cap:b | None -> b
    in
    match t.scripted with (c, _) :: _ -> Clock.capped c now ~cap:b | [] -> b

  let stop_set t =
    let i = Inject.stop t.inj in
    let injector = List.filter (Stop.mem i) [ Stop.Watched_fetch; Ppi_read ] in
    Stop.union (Stop.of_list injector) t.also

  let take_fields t fields =
    List.iter
      (fun (f : Rk86_stream.Raster.frame) ->
        match Cells.of_frame f with
        | Some c ->
            t.cells <- Some (f.cycle, c);
            t.fresh <- true;
            t.frames <- t.frames + 1
        | None -> ())
      fields

  let adapted t ~slice ~clocks ~ms =
    if t.adaptive && clocks = slice && ms > 0. then begin
      (* in float: slice times the budget passes 32 bits *)
      let target = float_of_int slice *. t.budget_ms /. ms in
      let target = int_of_float (Float.min target (float_of_int (2 * slice))) in
      let target = max (slice / 2) target in
      max min_slice (min max_slice target)
    end
    else slice

  let adapt t ~clocks ~ms = t.slice <- adapted t ~slice:t.slice ~clocks ~ms

  (* A round, whose batch [decode] takes and of which [events] and [fields] give what the loop needs.
     The decoded batch is none when no clock ran. *)
  let drive ?(poll = fun _ -> []) ?stop_at ?limit t ~decode ~events ~fields =
    if t.frozen then invalid_arg "Loop.round: a retier is in flight";
    (match limit with Some l when l < 1 -> invalid_arg "Loop.round: limit" | _ -> ());
    let now = cycle t in
    (match stop_at with
    | Some s when Clock.O.(now >= s) -> invalid_arg "Loop.round: at the stop"
    | _ -> ());
    let b = bound t ~stop_at in
    let b = match limit with Some l -> min b l | None -> b in
    (* two rounds in a row that run nothing would be a loop with no end *)
    let b = if b = 0 && t.still >= 2 then 1 else b in
    if b = 0 then begin
      t.still <- t.still + 1;
      deliver t ~now ~final:false ~events:[] ~polled:[];
      (None, { clocks = 0; ms = 0.; hits = Stop.none })
    end
    else begin
      t.still <- 0;
      let start = t.now_ms () in
      let data = E.run t.e ~clocks:b ~stop:(stop_set t) () in
      let out = match decode t.d data with Ok o -> o | Error m -> failwith ("decode: " ^ m) in
      let ms = t.now_ms () -. start in
      let end_ = cycle t in
      let clocks = Clock.diff end_ now in
      take_fields t (fields out);
      note_unmodelled t (events out);
      adapt t ~clocks ~ms;
      let final = Option.fold stop_at ~none:false ~some:(Clock.equal end_) in
      let polled = if final then [] else poll t in
      deliver t ~now:end_ ~final ~events:(events out) ~polled;
      (Some out, { clocks; ms; hits = E.hits t.e })
    end

  let round ?poll ?stop_at ?limit t =
    let fields (o : Decode.out) =
      List.filter_map (function Analysis.Field f -> Some f | _ -> None) o.records
    in
    let out, { clocks; ms; hits } =
      drive ?poll ?stop_at ?limit t ~decode:Decode.batch ~events:(fun o -> o.events) ~fields
    in
    let { Decode.events; records } =
      Option.value out ~default:{ Decode.events = []; records = [] }
    in
    { events; records; clocks; ms; hits }

  let live_round ?poll ?stop_at ?limit t =
    (match t.tier with Console -> () | Full -> invalid_arg "Loop.live_round: the full tier");
    snd
      (drive ?poll ?stop_at ?limit t ~decode:Decode.live_batch
         ~events:(fun o -> o.controls)
         ~fields:(fun o -> o.fields))

  let boundary t = deliver t ~now:(cycle t) ~final:false ~events:[] ~polled:[]
  let cells t = Option.map snd t.cells
  let frame_clock t = Option.map fst t.cells

  let take_fresh t =
    if t.fresh then begin
      t.fresh <- false;
      cells t
    end
    else None

  let frames t = t.frames
  let notes t = List.rev t.notes

  let take_notes t =
    let taken = List.rev t.untaken in
    t.untaken <- [];
    taken

  let lines t = List.rev t.lines

  let stop_clock t =
    let now = cycle t in
    let acted (l : Session.line) =
      Clock.O.(l.cycle >= now) && match l.action with Keys _ | Reset | Load _ -> true | _ -> false
    in
    if List.exists acted t.lines then Clock.add_int now 1 else now

  let session t =
    let header =
      { Session.image = Session.digest t.initial; rom = Session.rom_identity; policy = "monitor" }
    in
    { Session.header; lines = lines t @ [ { cycle = stop_clock t; action = Stop } ] }

  let initial t = t.initial
  let ram t = E.ram t.e

  let images t =
    List.map
      (fun d -> if d = Session.digest t.initial then t.initial else t.images ~sha256:d)
      (Session.digests (session t))

  let decoder t = t.d
  let tier t = t.tier
  let frozen t = t.frozen
  let breaks t = t.breaks

  let set_breaks t addrs =
    if List.exists (fun a -> a < 0 || a > 0xffff) addrs then
      invalid_arg "Loop.set_breaks: address out of range";
    let addrs = List.sort_uniq Int.compare addrs in
    List.iter (fun a -> if not (List.mem a addrs) then E.set_break t.e a false) t.breaks;
    List.iter (fun a -> if not (List.mem a t.breaks) then E.set_break t.e a true) addrs;
    t.breaks <- addrs

  let mem t view ~addr ~len =
    if addr < 0 || len < 0 || addr + len > 0x10000 then invalid_arg "Loop.mem: out of range";
    let read f a = match f with Some f -> Byte (f a) | None -> Unavailable in
    let ram = read (E.ram t.e) and rom = read (E.rom t.e) in
    let byte =
      match view with
      | Physical -> physical_byte ~ram ~rom
      | Cpu -> cpu_byte ~ram ~rom ~shadowed:(E.shadowed t.e)
    in
    Array.init len (fun i -> byte (addr + i))

  (* nothing is changed until nothing is left that can fail *)
  let set_tier t tier =
    if t.frozen then Error "a retier is in flight"
    else if tier = t.tier then Ok ()
    else
      try
        match E.ram t.e with
        | None -> Error "the engine cannot read its RAM"
        | Some byte ->
            let ram = String.init Rk86_spec.Ram.words (fun a -> Char.chr (byte a)) in
            let d = Decode.retier t.d (Samples.header ~tier ~watch:t.watch) ~ram in
            E.set_tier t.e tier;
            t.d <- d;
            t.tier <- tier;
            Ok ()
      with ex -> Error (Printexc.to_string ex)

  type retier = {
    loop : t;
    target : Samples.tier;
    at : Clock.t;
    mutable rslice : int;
    mutable pair : (E.t * Decode.t) option;
    mutable todo : Session.line list;  (** the log, to apply as the clock reaches it *)
    mutable open_ : bool;
  }

  let retier_start ?slice t target =
    if t.frozen then invalid_arg "Loop.retier_start: a retier is in flight";
    t.frozen <- true;
    let replayed (l : Session.line) =
      match l.action with Keys _ | Reset | Load _ -> true | Stop | Checkpoint _ -> false
    in
    {
      loop = t;
      target;
      at = cycle t;
      rslice = max 1 (Option.value slice ~default:t.slice);
      pair = None;
      todo = List.filter replayed (lines t);
      open_ = true;
    }

  let close_pair r =
    Option.iter
      (fun (e, d) ->
        (try ignore (Decode.close d) with _ -> ());
        try E.close e with _ -> ())
      r.pair;
    r.pair <- None

  (* the loop goes on as it was, or as the replacement has it, with what was asked in the meantime *)
  let resume r =
    r.open_ <- false;
    r.loop.frozen <- false;
    boundary r.loop

  let fraction r e =
    let at = Int64.to_float (Clock.to_int64 r.at) in
    if at = 0. then 1. else Int64.to_float (Clock.to_int64 (E.cycle e)) /. at

  let advance r =
    let t = r.loop in
    let e, d =
      match r.pair with
      | Some p -> p
      | None ->
          let e = E.create ~tier:r.target ~watch:t.watch ~images:t.images ~image:t.initial () in
          let d =
            try Decode.create ~image:t.initial ~resolve:t.images (E.header e)
            with ex ->
              E.close e;
              raise ex
          in
          r.pair <- Some (e, d);
          (e, d)
    in
    let rec due () =
      match r.todo with
      | l :: rest when Clock.O.(l.cycle <= E.cycle e) ->
          r.todo <- rest;
          E.apply e l.action;
          due ()
      | _ -> ()
    in
    due ();
    if Clock.O.(E.cycle e < r.at) then begin
      let now = E.cycle e in
      let b = Clock.capped r.at now ~cap:r.rslice in
      let b = match r.todo with l :: _ -> Clock.capped l.cycle now ~cap:b | [] -> b in
      let start = t.now_ms () in
      let data = E.run e ~clocks:b () in
      (match Decode.batch d data with Ok _ -> () | Error m -> failwith ("decode: " ^ m));
      r.rslice <- adapted t ~slice:r.rslice ~clocks:b ~ms:(t.now_ms () -. start);
      due ()
    end;
    if Clock.equal (E.cycle e) r.at then `Done else `Progress (fraction r e)

  let swap r =
    let t = r.loop in
    let e, d = Option.get r.pair in
    List.iter (fun a -> E.set_break e a true) t.breaks;
    let old_e = t.e and old_d = t.d in
    t.e <- e;
    t.d <- d;
    t.tier <- r.target;
    r.pair <- None;
    (try ignore (Decode.close old_d) with _ -> ());
    try E.close old_e with _ -> ()

  let retier_step r =
    if not r.open_ then invalid_arg "Loop.retier_step: the retier has ended";
    let attempt () =
      match advance r with
      | `Done ->
          swap r;
          `Done
      | `Progress _ as p -> p
    in
    match attempt () with
    | `Progress _ as p -> p
    | `Done ->
        resume r;
        `Done
    | exception ex ->
        close_pair r;
        resume r;
        `Failed (Printexc.to_string ex)

  let retier_cancel r =
    if r.open_ then begin
      close_pair r;
      resume r
    end

  let close t =
    ignore (Decode.close t.d);
    E.close t.e
end
