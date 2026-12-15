module Clock = Rk86_clock
module Events = Rk86_stream.Events
module Analysis = Rk86_stream.Analysis
module Samples = Rk86_stream.Samples
module Session = Rk86_session.Session
module Stop = Rk86_session.Stop
module Decode = Rk86_session.Decode

type item = Request of Inject.request | Action of Session.action

let min_slice = 1_000
let max_slice = 4_000_000

module Make (E : Rk86_session.Engine.S) = struct
  type t = {
    e : E.t;
    d : Decode.t;
    initial : string;
    images : sha256:string -> string;
    loaded : (string, string) Hashtbl.t;
    mutable inj : Inject.t;
    mutable slice : int;
    adaptive : bool;
    budget_ms : float;
    now_ms : unit -> float;
    mutable also : Stop.t;
    mutable pending : Inject.request list;  (** oldest first *)
    mutable scripted : (Clock.t * item) list;  (** by clock *)
    mutable lines : Session.line list;  (** newest first *)
    mutable notes : Inject.note list;  (** newest first *)
    mutable untaken : Inject.note list;  (** newest first *)
    mutable cells : (Clock.t * Cells.t) option;  (** with the end clock of its field *)
    mutable fresh : bool;
    mutable frames : int;
    mutable still : int;
  }

  type batch = { events : Events.t list; records : Analysis.record list; clocks : int; ms : float }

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
      initial = image;
      images;
      loaded;
      inj = Inject.create ?config ();
      slice;
      adaptive;
      budget_ms;
      now_ms;
      also = Stop.none;
      pending = [];
      scripted = [];
      lines = [];
      notes = [];
      untaken = [];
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
    t.notes <- List.rev_append o.notes t.notes;
    t.untaken <- List.rev_append o.notes t.untaken;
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
    Stop.of_list
      (List.filter (fun k -> Stop.mem i k || Stop.mem t.also k) [ Stop.Watched_fetch; Ppi_read ])

  let take_records t records =
    List.iter
      (function
        | Analysis.Field f -> (
            match Cells.of_frame f with
            | Some c ->
                t.cells <- Some (f.cycle, c);
                t.fresh <- true;
                t.frames <- t.frames + 1
            | None -> ())
        | _ -> ())
      records

  let adapt t ~clocks ~ms =
    if t.adaptive && clocks = t.slice && ms > 0. then begin
      (* in float: slice times the budget passes 32 bits *)
      let target = float_of_int t.slice *. t.budget_ms /. ms in
      let target = int_of_float (Float.min target (float_of_int (2 * t.slice))) in
      let target = max (t.slice / 2) target in
      t.slice <- max min_slice (min max_slice target)
    end

  let round ?(poll = fun _ -> []) ?stop_at t =
    let now = cycle t in
    (match stop_at with
    | Some s when Clock.O.(now >= s) -> invalid_arg "Loop.round: at the stop"
    | _ -> ());
    let b = bound t ~stop_at in
    (* two rounds in a row that run nothing would be a loop with no end *)
    let b = if b = 0 && t.still >= 2 then 1 else b in
    if b = 0 then begin
      t.still <- t.still + 1;
      deliver t ~now ~final:false ~events:[] ~polled:[];
      { events = []; records = []; clocks = 0; ms = 0. }
    end
    else begin
      t.still <- 0;
      let start = t.now_ms () in
      let data = E.run t.e ~clocks:b ~stop:(stop_set t) () in
      let out =
        match Decode.batch t.d data with Ok o -> o | Error m -> failwith ("decode: " ^ m)
      in
      let ms = t.now_ms () -. start in
      let end_ = cycle t in
      let clocks = Clock.diff end_ now in
      take_records t out.records;
      adapt t ~clocks ~ms;
      let final = Option.fold stop_at ~none:false ~some:(Clock.equal end_) in
      let polled = if final then [] else poll t in
      deliver t ~now:end_ ~final ~events:out.events ~polled;
      { events = out.events; records = out.records; clocks; ms }
    end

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

  let close t =
    ignore (Decode.close t.d);
    E.close t.e
end
