module Clock = Rk86_clock
module Frame = I8080_core.Frame
module Cpu_events = I8080_core.Events
module Cpu_bus = I8080_core.Bus
module Instr = I8080_core.Instr
module Pipeline = I8080_core.Pipeline

(* The master cycle of each T-state, as runs of equally spaced samples, newest first: a CPU tick that
   divides the master clock evenly takes one run however long the capture. *)
module Ticks = struct
  type run = { n : Clock.t; cycle : Clock.t; step : int; single : bool; last : Clock.t }
  type t = { count : Clock.t; runs : run list }

  let empty = { count = Clock.zero; runs = [] }
  let seeded ~count = { empty with count }

  (* two T-states further apart take a run each: a step is an int of 32 bits *)
  let widest = 1 lsl 24

  let add t cycle =
    let runs =
      match t.runs with
      | r :: rest when r.single && Clock.O.(cycle <= Clock.add_int r.cycle widest) ->
          { r with step = Clock.diff cycle r.cycle; single = false; last = cycle } :: rest
      | r :: rest when (not r.single) && Clock.equal cycle (Clock.add_int r.last r.step) ->
          { r with last = cycle } :: rest
      | l -> { n = t.count; cycle; step = 0; single = true; last = cycle } :: l
    in
    { count = Clock.add_int t.count 1; runs }

  let extend t k =
    match t.runs with
    | r :: rest when not r.single ->
        let last = Clock.add r.last (Clock.mul_int (Clock.of_int k) r.step) in
        { count = Clock.add_int t.count k; runs = { r with last } :: rest }
    | _ -> invalid_arg "Rk86 observe: no run of ticks to extend"

  let cycle t n =
    if Clock.O.(n >= t.count) then
      invalid_arg (Printf.sprintf "Rk86 observe: no T-state %s" (Clock.to_string n));
    let r = List.find (fun r -> Clock.O.(r.n <= n)) t.runs in
    Clock.add r.cycle (Clock.mul_int (Clock.delta n r.n) r.step)
end

(* a CPU event at the master cycles of the T-states it names *)
let at_cycles ticks ~last (ev : Cpu_events.t) =
  let at = Ticks.cycle ticks in
  let point n = Events.Cpu { first = None; cycle = at n; ev } in
  let span first stop = Events.Cpu { first = Some (at first); cycle = at stop; ev } in
  match ev with
  | Bus (Cpu_bus.Start { at = n; _ } | Cpu_bus.Reset { at = n; _ } | Cpu_bus.Note { at = n; _ })
  | Instr (Instr.Note { at = n; _ })
  | Instr (Instr.Halt_evidence { first = n; _ }) ->
      point n
  | Bus (Cpu_bus.Done c | Cpu_bus.Abandoned { cycle = c; _ }) -> span c.first c.last
  | Instr (Instr.Instruction i) -> span i.first i.last
  | End _ -> Events.Cpu { first = None; cycle = last; ev }

type snapshot = {
  regs : I8080_core.Regs.t;
  pc : int;
  raw_pc : int option;
  cycle : Clock.t;
  epoch : int;
}

type state = {
  commits : Commits.t;
  cpu : Pipeline.t;
  ticks : Ticks.t;
  reset_seen : bool;  (** since the last T-state *)
  in_reset : bool;  (** as of the last clock *)
  handshake : Events.dma option;  (** as of its last change; none until the next clock says *)
  target : Events.fill;  (** of the CRTC's fill, as of its last change *)
  last : Clock.t;
  snapshot : snapshot option;
}

let released =
  {
    Events.cycle = Clock.zero;
    drq = Some false;
    hrq = Some false;
    hlda = Some false;
    dack = Some 0;
    tc = Some false;
  }

let no_fill = { Events.cycle = Clock.zero; buf = Some 0; field = Some 0; row = Some 0 }

type out = Sample of Clock.t * Frame.t | Event of Events.t

type master = {
  commit : bool option;
  write : bool option;
  addr : int option;
  data : int option;
  owner : int option;
  ppi_read : bool option;
  ppi_write : bool option;
  ppi_pa : int option;
  ppi_pb : int option;
  ppi_pc : int option;
  hrq : bool option;
  dack : int option;
  tc : bool option;
  unsupported : int option;
}

type video = {
  drq : bool option;
  strobe : bool option;
  at : Events.scan;  (** the raster and its video, every master clock *)
  fill : Events.fill;
  frame : bool option;
  underrun : bool option;
}

let same_bool (a : bool option) (b : bool option) =
  match (a, b) with Some x, Some y -> Bool.equal x y | None, None -> true | _ -> false

let same_int (a : int option) (b : int option) =
  match (a, b) with Some x, Some y -> Int.equal x y | None, None -> true | _ -> false

(* equal but for the clock *)
let same_dma (a : Events.dma) (b : Events.dma) =
  same_bool a.drq b.drq && same_bool a.hrq b.hrq && same_bool a.hlda b.hlda
  && same_int a.dack b.dack && same_bool a.tc b.tc

let same_fill (a : Events.fill) (b : Events.fill) =
  same_int a.buf b.buf && same_int a.field b.field && same_int a.row b.row

(* the event of a PPI strobe in this master clock *)
let ppi_events ~cycle (m : master) =
  let strobe write =
    Events.Ppi
      {
        cycle;
        write;
        port = Option.map (fun a -> a land 3) m.addr;
        data = m.data;
        pa = m.ppi_pa;
        pb = m.ppi_pb;
        pc = m.ppi_pc;
      }
  in
  match (m.ppi_read, m.ppi_write) with
  | Some r, Some w -> (if r then [ strobe false ] else []) @ if w then [ strobe true ] else []
  | _ -> [ Events.Bus (Commits.Note { cycle; msg = "a PPI strobe is unknown (X or Z)" }) ]

(* the event of the strobes of unmodelled accesses in this master clock *)
let unsupported_events ~cycle (m : master) =
  match m.unsupported with
  | Some 0 -> []
  | Some devices -> [ Events.Unsupported { cycle; devices } ]
  | None ->
      [ Events.Bus (Commits.Note { cycle; msg = "an unsupported strobe is unknown (X or Z)" }) ]

(* the events of the CRTC in this master clock: its fill target where it changed, then its strobes *)
let crtc_events ~cycle ~(last : Events.fill) (v : video) =
  let at = { v.at with cycle } and fill = { v.fill with cycle } in
  let moved = not (same_fill fill last) in
  let target = if moved then fill else last in
  let strobe s event =
    match s with
    | Some true -> [ Events.Crtc event ]
    | Some false -> []
    | None -> [ Events.Bus (Commits.Note { cycle; msg = "a CRTC strobe is unknown (X or Z)" }) ]
  in
  ( target,
    (if moved then [ Events.Crtc (Fill target) ] else [])
    @ strobe v.strobe (Scan at)
    @ strobe v.frame (Frame { cycle; field = v.at.field })
    @ strobe v.underrun (Underrun fill) )

let fetch ~tick ~sync ~dout ~a = if tick && sync && dout = 0xa2 then Some a else None

module Watch = struct
  let label ?(offset = 0) name =
    match Labels.address name with
    | Some a -> a + offset
    | None -> failwith ("Rk86 Observe.Watch: no label " ^ name)

  (* FE6A follows entry_getc's wait loop (FE63-FE67), F9AA the check of F4 in check_press_f4 *)
  let monitor =
    [
      label "ENTRY_GETC";
      label ~offset:7 "ENTRY_GETC";
      label "PROCESS_RUSLAT";
      label ~offset:6 "CHECK_PRESS_F4";
      label "ENTRY_PUTC";
    ]
end

(* [fetched]: the address of a watched fetch in this clock; [watching]: a watch set was given *)
let step_with ~watching ~fetched ~cycle ~tick ~time st ((f : Frame.t), (m : master), (v : video)) =
  let commits, bouts =
    Commits.step st.commits
      {
        Commits.cycle;
        reset = f.reset;
        a = f.a;
        dbin = f.dbin;
        wr_n = f.wr_n;
        commit = m.commit;
        write = m.write;
        addr = m.addr;
        data = m.data;
        owner = Option.map (fun o -> if o = 0 then Commits.Cpu else Commits.Dma) m.owner;
      }
  in
  let now = { Events.cycle; drq = v.drq; hrq = m.hrq; hlda = f.hlda; dack = m.dack; tc = m.tc } in
  let changed = match st.handshake with Some h -> not (same_dma now h) | None -> false in
  let handshake = if changed || st.handshake = None then Some now else st.handshake in
  let target, crtc = crtc_events ~cycle ~last:st.target v in
  let bouts =
    List.map
      (fun e -> Event e)
      (List.map (fun o -> Events.Bus o) bouts
      @ ppi_events ~cycle m
      @ (if changed then [ Events.Dma now ] else [])
      @ crtc @ unsupported_events ~cycle m)
  in
  let release =
    if watching && st.in_reset && f.reset = Some false then
      [ Event (Events.Reset_release { cycle }) ]
    else []
  in
  let fetched =
    match fetched with Some addr -> [ Event (Events.Fetch { cycle; addr }) ] | None -> []
  in
  let bouts = bouts @ release @ fetched in
  let reset_seen = st.reset_seen || f.reset = Some true in
  let st =
    {
      st with
      commits;
      reset_seen;
      in_reset = f.reset = Some true;
      handshake;
      target;
      last = cycle;
      snapshot = (if f.reset = Some true then None else st.snapshot);
    }
  in
  if not tick then (st, bouts)
  else
    let frame =
      { f with n = st.ticks.count; time; reset = (if reset_seen then Some true else f.reset) }
    in
    let ticks = Ticks.add st.ticks cycle in
    let cpu, evs = Pipeline.step st.cpu frame in
    let evs = List.map (fun e -> Event (at_cycles ticks ~last:cycle e)) evs in
    let snapshot =
      Option.map
        (fun (s : Instr.snapshot) ->
          {
            regs = s.regs;
            pc = s.pc;
            raw_pc = s.raw_pc;
            cycle = Ticks.cycle ticks s.at;
            epoch = s.epoch;
          })
        (Pipeline.snapshot cpu)
    in
    ({ st with cpu; ticks; reset_seen = false; snapshot }, bouts @ (Sample (cycle, frame) :: evs))

let step ?watch ~cycle ~tick ~time st (((f : Frame.t), _, _) as input) =
  let fetched =
    match (watch, f.sync, f.dout, f.a) with
    | Some watch, Some sync, Some dout, Some a -> (
        match fetch ~tick ~sync ~dout ~a with Some a when List.mem a watch -> Some a | _ -> None)
    | _ -> None
  in
  step_with ~watching:(Option.is_some watch) ~fetched ~cycle ~tick ~time st input

let last st = st.last

let finish ~last st =
  List.map (fun o -> Event (Events.Bus o)) (Commits.finish ~last st.commits)
  @ List.map (fun e -> Event (at_cycles st.ticks ~last e)) (Pipeline.finish st.cpu)

let init snapshot =
  {
    commits = Commits.init;
    cpu = Pipeline.init snapshot;
    ticks = Ticks.empty;
    reset_seen = false;
    in_reset = false;
    handshake = Some released;
    target = no_fill;
    last = Clock.zero;
    snapshot = None;
  }

let state_snapshot st = st.snapshot

(* The options of a record's values are shared where they can be: a scan has ten, and a field thousands of
   scans. *)
let some_true = Some true
let some_false = Some false
let share_flag v = if v <> 0 then some_true else some_false
let small = Array.init 256 Option.some
let share v = if v land lnot 0xff = 0 then small.(v) else Some v

(* for a value that stays the same from scan to scan: the last option *)
let share_last () =
  let last = ref None in
  fun v ->
    match !last with
    | Some n when Int.equal n v -> !last
    | _ ->
        last := Some v;
        !last

(* the frame and the roles of a record, [field] sharing its field numbers; a role the tier does not send takes the value of an idle
   machine, so it reports nothing *)
let of_record ~field:share_field (h : Samples.header) =
  let index name = List.find_index (fun (n, _) -> n = name) h.roles in
  let num name default =
    match index name with
    | Some i -> fun (r : Samples.record) -> r.values.(i)
    | None -> fun _ -> default
  in
  let some name default =
    match index name with
    | Some i -> fun (r : Samples.record) -> share r.values.(i)
    | None ->
        let absent = Some default in
        fun _ -> absent
  in
  let flag name default =
    match index name with
    | Some i -> fun (r : Samples.record) -> share_flag r.values.(i)
    | None ->
        let absent = Some (default <> 0) in
        fun _ -> absent
  in
  let a = some "a" 0 and di = some "di" 0 and dout = num "dout" 0 and dout_en = num "dout_en" 0 in
  let sync = flag "sync" 0 and dbin = flag "dbin" 0 and wr_n = flag "wr_n" 1 in
  let wait = flag "wait" 0 and hlda = flag "hlda" 0 and inte = flag "inte" 0 in
  let ready = flag "ready" 1 and hold = flag "hold" 0 and int_ = flag "int_req" 0 in
  let reset = flag "rst_in" 0 and tick = num "tick" 0 in
  let acc = some "acc" 0 and bc = some "bc" 0 and de = some "de" 0 and hl = some "hl" 0 in
  let sp = some "sp" 0 and pc = some "pc" 0 and wz = some "wz" 0 in
  let z = some "z" 0 and s = some "s" 0 and p = some "p" 0 and c = some "c" 0 in
  let ac = some "ac" 0 in
  let commit = flag "bus_commit" 0 and write = flag "bus_write" 0 in
  let addr = some "bus_addr" 0 and data = some "bus_data" 0 and owner = some "bus_owner" 0 in
  let ppi_read = flag "ppi_read" 0 and ppi_write = flag "ppi_write" 0 in
  let ppi_pa = some "ppi_pa" 0 and ppi_pb = some "ppi_pb" 0 and ppi_pc = some "ppi_pc" 0 in
  let hrq = flag "hrq" 0 and dack = some "dack" 0 and tc = flag "tc" 0 and drq = flag "drq" 0 in
  let strobe = flag "scan" 0 and field = num "scan_field" 0 and row = some "scan_row" 0 in
  let field r = share_field (field r) in
  let line = some "scan_line" 0 and column = some "scan_column" 0 in
  let char = some "scan_char" 0 and attr = some "scan_attr" 0 in
  let vsp = flag "scan_vsp" 0 and lten = flag "scan_lten" 0 and rvv = flag "scan_rvv" 0 in
  let hlgt = flag "scan_hlgt" 0 and cursor = flag "scan_cursor" 0 in
  let buf = some "fill_buf" 0 and fill_field = some "fill_field" 0 in
  let fill_row = some "fill_row" 0 and frame = flag "frame" 0 and underrun = flag "underrun" 0 in
  let unsupported = some "unsupported" 0 in
  let regs_of (r : Samples.record) =
    Some
      {
        Frame.acc = acc r;
        bc = bc r;
        de = de r;
        hl = hl r;
        sp = sp r;
        pc = pc r;
        wz = wz r;
        z = z r;
        s = s r;
        p = p r;
        c = c r;
        ac = ac r;
        swap = Frame.Fixed;
      }
  in
  let regs_of =
    let names = [ "acc"; "bc"; "de"; "hl"; "sp"; "pc"; "wz"; "z"; "s"; "p"; "c"; "ac" ] in
    if List.exists (fun n -> index n <> None) names then regs_of
    else
      let idle = regs_of { cycle = Clock.zero; tags = 0; fetch = None; values = [||] } in
      fun _ -> idle
  in
  fun (r : Samples.record) ->
    let f =
      {
        Frame.n = Clock.zero;
        time = 0L;
        a = a r;
        dout = (if dout_en r <> 0 then Some (dout r) else None);
        din = di r;
        sync = sync r;
        dbin = dbin r;
        wr_n = wr_n r;
        wait = wait r;
        hlda = hlda r;
        inte = inte r;
        ready = ready r;
        hold = hold r;
        int_ = int_ r;
        reset = reset r;
        regs = regs_of r;
      }
    in
    let m =
      {
        commit = commit r;
        write = write r;
        addr = addr r;
        data = data r;
        owner = owner r;
        ppi_read = ppi_read r;
        ppi_write = ppi_write r;
        ppi_pa = ppi_pa r;
        ppi_pb = ppi_pb r;
        ppi_pc = ppi_pc r;
        hrq = hrq r;
        dack = dack r;
        tc = tc r;
        unsupported = unsupported r;
      }
    in
    let v =
      {
        drq = drq r;
        strobe = strobe r;
        at =
          {
            Events.cycle = Clock.zero;
            field = field r;
            row = row r;
            line = line r;
            column = column r;
            char = char r;
            attr = attr r;
            vsp = vsp r;
            lten = lten r;
            rvv = rvv r;
            hlgt = hlgt r;
            cursor = cursor r;
          };
        fill = { Events.cycle = Clock.zero; buf = buf r; field = fill_field r; row = fill_row r };
        frame = frame r;
        underrun = underrun r;
      }
    in
    (f, m, v, tick r <> 0)

(* The console roles that the shortcut of [live] was reviewed for, in the order of their values. Written
   out, not taken from Samples: a role added there must end the shortcut until [plain] knows it. *)
let reviewed =
  [
    ("rst_in", 1);
    ("bus_addr", 16);
    ("bus_data", 8);
    ("ppi_read", 1);
    ("ppi_write", 1);
    ("ppi_pa", 8);
    ("ppi_pb", 8);
    ("ppi_pc", 8);
    ("scan", 1);
    ("scan_field", 16);
    ("scan_row", 7);
    ("scan_line", 4);
    ("scan_column", 8);
    ("scan_char", 7);
    ("scan_attr", 6);
    ("scan_vsp", 1);
    ("scan_lten", 1);
    ("scan_rvv", 1);
    ("scan_hlgt", 1);
    ("scan_cursor", 1);
    ("fill_buf", 1);
    ("fill_field", 16);
    ("fill_row", 7);
    ("frame", 1);
    ("underrun", 1);
    ("unsupported", 4);
  ]

let scan_only = Samples.tags [ Scan ]

(* a record of the reviewed roles whose one event is a scan, and that changes no state but the clock,
   given that the last record left the machine out of RESET and with this fill target *)
let plain (target : Events.fill) (r : Samples.record) =
  let v = r.values in
  let same saved (n : int) = match saved with Some s -> Int.equal s n | None -> false in
  r.tags = scan_only && Option.is_none r.fetch
  && v.(8) = 1
  && v.(0) = 0
  && v.(3) = 0
  && v.(4) = 0
  && v.(23) = 0
  && v.(24) = 0
  && v.(25) = 0
  && same target.buf v.(20)
  && same target.field v.(21)
  && same target.row v.(22)

let scan_of ~field (r : Samples.record) : Events.scan =
  let v = r.values in
  {
    cycle = r.cycle;
    field = field v.(9);
    row = share v.(10);
    line = share v.(11);
    column = share v.(12);
    char = share v.(13);
    attr = share v.(14);
    vsp = share_flag v.(15);
    lten = share_flag v.(16);
    rvv = share_flag v.(17);
    hlgt = share_flag v.(18);
    cursor = share_flag v.(19);
  }

type decoder = {
  rule : I8080_core.Snapshot.t;
  header : Samples.header;
  decode : Samples.record -> Frame.t * master * video * bool;
  on_frame : cycle:Clock.t -> Frame.t -> unit;
  mutable state : state;
  mutable next : Clock.t;  (** the clock the next batch begins at *)
  field : int -> int option;  (** shares the numbers of its fields *)
  shortcut : bool;  (** the header has the reviewed roles *)
  mutable seen : bool;  (** a record of this header took the general path *)
}

let of_samples ?(on_frame = fun ~cycle:_ _ -> ()) ~snapshot header =
  let field = share_last () in
  {
    rule = snapshot;
    header;
    decode = of_record ~field header;
    field;
    on_frame;
    state = init snapshot;
    next = Clock.zero;
    shortcut = header.roles = reviewed;
    seen = false;
  }

let retier d (header : Samples.header) =
  let st = d.state in
  let fresh = init d.rule in
  let state =
    if Clock.equal d.next Clock.zero then fresh
    else
      {
        fresh with
        commits = Commits.resume st.commits;
        cpu = Pipeline.init ~epoch:(Commits.epoch st.commits) ~in_reset:st.in_reset d.rule;
        in_reset = st.in_reset;
        (* the console tier sends no handshake: its values there are an idle machine's *)
        handshake = (match header.tier with Full -> None | Console -> Some released);
        target = st.target;
        last = st.last;
      }
  in
  {
    d with
    header;
    decode = of_record ~field:d.field header;
    state;
    shortcut = header.roles = reviewed;
    seen = false;
  }

let events outs d =
  List.filter_map
    (function
      | Event e -> Some e
      | Sample (cycle, f) ->
          d.on_frame ~cycle f;
          None)
    outs

(* the events of a record *)
let general d (r : Samples.record) =
  let f, m, v, tick = d.decode r in
  (* only a T-state's frame carries the time *)
  let time = if tick then Clock.to_int64 r.cycle else 0L in
  let st, outs =
    step_with ~watching:true ~fetched:r.fetch ~cycle:r.cycle ~tick ~time d.state (f, m, v)
  in
  d.state <- st;
  d.seen <- true;
  events outs d

(* the batch's entries, and the position after it *)
let read d ?pos batch ~f =
  match Samples.Reader.batch d.header ?pos batch ~f with
  | Error _ as e -> e
  | Ok b when not (Clock.equal b.start d.next) ->
      Error
        (Printf.sprintf "the batch begins at clock %s, expected %s" (Clock.to_string b.start)
           (Clock.to_string d.next))
  | Ok b ->
      d.next <- b.end_;
      Ok b.next

let decode d ?pos batch =
  let out = ref [] in
  let entry = function
    | Samples.Marker { cycle; marker } -> out := Events.Action { cycle; marker } :: !out
    | Samples.Record r -> out := List.rev_append (general d r) !out
  in
  Result.map (fun next -> (List.rev !out, next)) (read d ?pos batch ~f:entry)

let live d ?pos batch ~settled ~scan ~event =
  let ready () =
    d.shortcut && d.seen && (not d.state.in_reset) && Commits.idle d.state.commits && settled ()
  in
  let short = ref (ready ()) in
  (* the clock of the last scan that came by the shortcut, until the state has it *)
  let last = ref d.state.last and behind = ref false in
  let catch_up () =
    if !behind then begin
      d.state <- { d.state with last = !last };
      behind := false
    end
  in
  let entry = function
    | Samples.Marker { cycle; marker } -> event (Events.Action { cycle; marker })
    | Samples.Record r when !short && plain d.state.target r ->
        last := r.cycle;
        behind := true;
        scan (scan_of ~field:d.field r)
    | Samples.Record r ->
        catch_up ();
        List.iter event (general d r);
        short := ready ()
  in
  let result = read d ?pos batch ~f:entry in
  catch_up ();
  result

let sampled d = d.state.last
let snapshot d = state_snapshot d.state

let close d =
  let last = if Clock.equal d.next Clock.zero then Clock.zero else Clock.add_int d.next (-1) in
  events (finish ~last d.state) d
