open Hwfrp
module Frame = I8080_trace.Frame
module Cpu_events = I8080_trace.Events
module Cpu_bus = I8080_trace.Bus
module Instr = I8080_trace.Instr
module Pipeline = I8080_trace.Pipeline
module Discover = I8080_trace.Discover
module Reference = Ovcd_types.Reference

type stats = { cycles : int; tstates : int; diagnostics : Diag.t list }
type capture = { events : Events.t list; frames : (int * Frame.t) list; stats : stats }

let bind_check (b : Profile.binding) tr =
  let sigs = Discover.signals tr in
  match
    List.filter_map
      (fun (p : Discover.probe) ->
        if Discover.find sigs p = Discover.Present then None
        else
          Some
            (Printf.sprintf "binding %s, role %s: no signal %s of width %d" b.name p.name
               (String.concat "." p.path) p.width))
      (Profile.probes b)
  with
  | [] -> Ok ()
  | l -> Error l

(* The master cycle of each T-state, as runs of equally spaced samples, newest first: a CPU tick that
   divides the master clock evenly takes one run however long the capture. *)
module Ticks = struct
  type run = { n : int; cycle : int; step : int; length : int }
  type t = { count : int; runs : run list }

  let empty = { count = 0; runs = [] }

  let add t cycle =
    let runs =
      match t.runs with
      | r :: rest when r.length = 1 -> { r with step = cycle - r.cycle; length = 2 } :: rest
      | r :: rest when cycle = r.cycle + (r.step * r.length) ->
          { r with length = r.length + 1 } :: rest
      | l -> { n = t.count; cycle; step = 0; length = 1 } :: l
    in
    { count = t.count + 1; runs }

  let cycle t n =
    if n < 0 || n >= t.count then invalid_arg (Printf.sprintf "Rk86 observe: no T-state %d" n);
    let r = List.find (fun r -> r.n <= n) t.runs in
    r.cycle + (r.step * (n - r.n))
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

type state = {
  commits : Commits.t;
  cpu : Pipeline.t;
  ticks : Ticks.t;
  reset_seen : bool;  (** since the last T-state *)
  handshake : Events.dma;  (** as of its last change *)
  target : Events.fill;  (** of the CRTC's fill, as of its last change *)
  last : int;
}

let released =
  {
    Events.cycle = 0;
    drq = Some false;
    hrq = Some false;
    hlda = Some false;
    dack = Some 0;
    tc = Some false;
  }

let no_fill = { Events.cycle = 0; buf = Some 0; field = Some 0; row = Some 0 }

type out = Sample of int * Frame.t | Event of Events.t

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
}

type video = {
  drq : bool option;
  strobe : bool option;
  at : Events.scan;  (** the raster and its video, every master clock *)
  fill : Events.fill;
  frame : bool option;
  underrun : bool option;
}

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

(* the events of the CRTC in this master clock: its fill target where it changed, then its strobes *)
let crtc_events ~cycle ~(last : Events.fill) (v : video) =
  let at = { v.at with cycle } and fill = { v.fill with cycle } in
  let moved = { fill with cycle = last.cycle } <> last in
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

let step ~(tick : Trace.tick) st ((f : Frame.t), (m : master), (v : video)) =
  let cycle = tick.index in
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
  let changed = { now with cycle = st.handshake.cycle } <> st.handshake in
  let handshake = if changed then now else st.handshake in
  let target, crtc = crtc_events ~cycle ~last:st.target v in
  let bouts =
    List.map
      (fun e -> Event e)
      (List.map (fun o -> Events.Bus o) bouts
      @ ppi_events ~cycle m
      @ (if changed then [ Events.Dma now ] else [])
      @ crtc)
  in
  let reset_seen = st.reset_seen || f.reset = Some true in
  let st = { st with commits; reset_seen; handshake; target; last = cycle } in
  if not tick.enabled then (st, bouts)
  else
    let frame =
      {
        f with
        n = st.ticks.count;
        time = Ovcd_types.Timestamp.to_int64 tick.time;
        reset = (if reset_seen then Some true else f.reset);
      }
    in
    let ticks = Ticks.add st.ticks cycle in
    let cpu, evs = Pipeline.step st.cpu frame in
    let evs = List.map (fun e -> Event (at_cycles ticks ~last:cycle e)) evs in
    ({ st with cpu; ticks; reset_seen = false }, bouts @ (Sample (cycle, frame) :: evs))

let finish st =
  List.map (fun o -> Event (Events.Bus o)) (Commits.finish st.commits)
  @ List.map (fun e -> Event (at_cycles st.ticks ~last:st.last e)) (Pipeline.finish st.cpu)

(* the values of [roles] (a name, a path and a width each), [None] where unknown *)
let values tr net clk ~model roles =
  let at s = Reference.of_list (Profile.path s) in
  let scope =
    Bind.flat net tr clk ~model (List.map (fun (name, path, _) -> (name, at path)) roles)
  in
  Sig.map
    (List.map (fun v -> Option.map Bits.to_int_exn (Logic.to_known v)))
    (Sig.all (List.map (fun (name, _, _) -> Bind.signal ~purpose:name scope name Bind.logic) roles))

let bool = Option.map (fun v -> v <> 0)

let master_signals (b : Profile.binding) tr net clk =
  let w = Roles.port_widths and p = b.paths in
  let roles =
    [
      ("bus_commit", p.bus_commit, w.bus_commit);
      ("bus_write", p.bus_write, w.bus_write);
      ("bus_addr", p.bus_addr, w.bus_addr);
      ("bus_data", p.bus_data, w.bus_data);
      ("bus_owner", p.bus_owner, w.bus_owner);
      ("ppi_read", p.ppi_read, w.ppi_read);
      ("ppi_write", p.ppi_write, w.ppi_write);
      ("ppi_pa", p.ppi_pa, w.ppi_pa);
      ("ppi_pb", p.ppi_pb, w.ppi_pb);
      ("ppi_pc", p.ppi_pc, w.ppi_pc);
      ("hrq", p.hrq, w.hrq);
      ("dack", p.dack, w.dack);
      ("tc", p.tc, w.tc);
    ]
  in
  Sig.map
    (function
      | [
          commit;
          write;
          addr;
          data;
          owner;
          ppi_read;
          ppi_write;
          ppi_pa;
          ppi_pb;
          ppi_pc;
          hrq;
          dack;
          tc;
        ] ->
          {
            commit = bool commit;
            write = bool write;
            addr;
            data;
            owner;
            ppi_read = bool ppi_read;
            ppi_write = bool ppi_write;
            ppi_pa;
            ppi_pb;
            ppi_pc;
            hrq = bool hrq;
            dack;
            tc = bool tc;
          }
      | _ -> assert false)
    (values tr net clk ~model:"rk86" roles)

let video_signals (b : Profile.binding) tr net clk =
  let w = Roles.port_widths and p = b.paths in
  let roles =
    [
      ("drq", p.drq, w.drq);
      ("scan", p.scan, w.scan);
      ("scan_field", p.scan_field, w.scan_field);
      ("scan_row", p.scan_row, w.scan_row);
      ("scan_line", p.scan_line, w.scan_line);
      ("scan_column", p.scan_column, w.scan_column);
      ("scan_char", p.scan_char, w.scan_char);
      ("scan_attr", p.scan_attr, w.scan_attr);
      ("scan_vsp", p.scan_vsp, w.scan_vsp);
      ("scan_lten", p.scan_lten, w.scan_lten);
      ("scan_rvv", p.scan_rvv, w.scan_rvv);
      ("scan_hlgt", p.scan_hlgt, w.scan_hlgt);
      ("scan_cursor", p.scan_cursor, w.scan_cursor);
      ("fill_buf", p.fill_buf, w.fill_buf);
      ("fill_field", p.fill_field, w.fill_field);
      ("fill_row", p.fill_row, w.fill_row);
      ("frame", p.frame, w.frame);
      ("underrun", p.underrun, w.underrun);
    ]
  in
  Sig.map
    (function
      | [
          drq;
          strobe;
          field;
          row;
          line;
          column;
          char;
          attr;
          vsp;
          lten;
          rvv;
          hlgt;
          cursor;
          buf;
          fill_field;
          fill_row;
          frame;
          underrun;
        ] ->
          let at =
            {
              Events.cycle = 0;
              field;
              row;
              line;
              column;
              char;
              attr;
              vsp = bool vsp;
              lten = bool lten;
              rvv = bool rvv;
              hlgt = bool hlgt;
              cursor = bool cursor;
            }
          in
          {
            drq = bool drq;
            strobe = bool strobe;
            at;
            fill = { Events.cycle = 0; buf; field = fill_field; row = fill_row };
            frame = bool frame;
            underrun = bool underrun;
          }
      | _ -> assert false)
    (values tr net clk ~model:"rk86-crtc" roles)

let with_events ?(on_frame = fun ~cycle:_ _ -> ()) (b : Profile.binding) tr use =
  Result.map
    (fun () ->
      let m = Profile.cpu_manifest b in
      let net = Net.create () in
      let (Clock.Any clk) =
        Bind.clock net tr ~model:"rk86" ~purpose:"master clock and CPU tick" ~name:"master"
          ?enable:(Option.map Reference.of_list m.clock.enable)
          (match b.rule with
          | After_rising -> Trace.After_rising
          | After_falling -> Trace.After_falling
          | Before_rising -> Trace.Before_rising)
          (Reference.of_list m.clock.path)
      in
      let input =
        Sig.map2
          (fun f (m, v) -> (f, m, v))
          (I8080_trace.Observe.pins m tr net clk)
          (Sig.map2 (fun m v -> (m, v)) (master_signals b tr net clk) (video_signals b tr net clk))
      in
      let spec =
        {
          Machine.name = "rk86_observe";
          init =
            {
              commits = Commits.init;
              cpu = Pipeline.init m.snapshot;
              ticks = Ticks.empty;
              reset_seen = false;
              handshake = released;
              target = no_fill;
              last = 0;
            };
          step;
          finish;
          every_tick = true;
        }
      in
      let outs, _ = Machine.run spec input in
      let port = Port.create outs in
      let tstates = ref 0 in
      Ev.subscribe outs
        (List.iter (function
          | Sample (cycle, frame) ->
              incr tstates;
              on_frame ~cycle frame
          | Event _ -> ()));
      let sched =
        match Sched.compile net with Ok s -> s | Error _ -> failwith "rk86_observe: net"
      in
      let sampler = Sampler.create tr (Net.domains net) in
      let running = Run.start sched sampler in
      let next () =
        match Port.poll running port with
        | Port.Item outs -> Some outs
        | Port.Ended -> None
        | Port.Paused | Port.Starved -> failwith "rk86_observe: the trace stalled"
      in
      let events =
        Seq.of_dispenser next |> Seq.concat_map List.to_seq
        |> Seq.filter_map (function Event e -> Some e | Sample _ -> None)
      in
      let x = use events in
      let rec drain () = if Option.is_some (next ()) then drain () in
      drain ();
      let stats = Run.finish running in
      ( x,
        {
          cycles = stats.Sched.ticks.(0);
          tstates = !tstates;
          diagnostics = List.of_seq (Diag.stream net) @ Diag.summarize sampler;
        } ))
    (bind_check b tr)

let fold ?on_frame ~init ~f b tr = with_events ?on_frame b tr (Seq.fold_left f init)

let run b tr =
  let frames = ref [] in
  let on_frame ~cycle f = frames := (cycle, f) :: !frames in
  Result.map
    (fun (events, stats) -> { events = List.rev events; frames = List.rev !frames; stats })
    (fold ~on_frame ~init:[] ~f:(fun acc e -> e :: acc) b tr)
