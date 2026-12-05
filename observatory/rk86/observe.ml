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
  last : int;
}

let released =
  { Events.cycle = 0; hrq = Some false; hlda = Some false; dack = Some 0; tc = Some false }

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

let step ~(tick : Trace.tick) st ((f : Frame.t), (m : master)) =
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
  let bouts =
    List.map (fun e -> Event e) (List.map (fun o -> Events.Bus o) bouts @ ppi_events ~cycle m)
  in
  let now = { Events.cycle; hrq = m.hrq; hlda = f.hlda; dack = m.dack; tc = m.tc } in
  let changed = { now with cycle = st.handshake.cycle } <> st.handshake in
  let handshake = if changed then now else st.handshake in
  let bouts = if changed then bouts @ [ Event (Events.Dma now) ] else bouts in
  let reset_seen = st.reset_seen || f.reset = Some true in
  let st = { st with commits; reset_seen; handshake; last = cycle } in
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

let master_signals (b : Profile.binding) tr net clk =
  let w = Roles.port_widths and p = b.paths in
  let at s = Reference.of_list (Profile.path s) in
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
  let scope =
    Bind.flat net tr clk ~model:"rk86" (List.map (fun (name, path, _) -> (name, at path)) roles)
  in
  let sigs =
    Sig.all (List.map (fun (name, _, _) -> Bind.signal ~purpose:name scope name Bind.logic) roles)
  in
  Sig.map
    (fun l ->
      match List.map (fun v -> Option.map Bits.to_int_exn (Logic.to_known v)) l with
      | [
       commit; write; addr; data; owner; ppi_read; ppi_write; ppi_pa; ppi_pb; ppi_pc; hrq; dack; tc;
      ] ->
          let bool = Option.map (fun v -> v <> 0) in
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
    sigs

let fold ?(on_frame = fun ~cycle:_ _ -> ()) ~init ~f (b : Profile.binding) tr =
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
          (fun f m -> (f, m))
          (I8080_trace.Observe.pins m tr net clk)
          (master_signals b tr net clk)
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
              last = 0;
            };
          step;
          finish;
          every_tick = true;
        }
      in
      let outs, _ = Machine.run spec input in
      let acc = ref init and tstates = ref 0 in
      Ev.subscribe outs
        (List.iter (function
          | Sample (cycle, frame) ->
              incr tstates;
              on_frame ~cycle frame
          | Event e -> acc := f !acc e));
      let sched =
        match Sched.compile net with Ok s -> s | Error _ -> failwith "rk86_observe: net"
      in
      let sampler = Sampler.create tr (Net.domains net) in
      let stats = Sched.run sched sampler in
      ( !acc,
        {
          cycles = stats.ticks.(0);
          tstates = !tstates;
          diagnostics = List.of_seq (Diag.stream net) @ Diag.summarize sampler;
        } ))
    (bind_check b tr)

let run b tr =
  let frames = ref [] in
  let on_frame ~cycle f = frames := (cycle, f) :: !frames in
  Result.map
    (fun (events, stats) -> { events = List.rev events; frames = List.rev !frames; stats })
    (fold ~on_frame ~init:[] ~f:(fun acc e -> e :: acc) b tr)
