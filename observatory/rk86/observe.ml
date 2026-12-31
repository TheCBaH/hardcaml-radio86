include Rk86_stream.Observe
open Hwfrp
module Frame = I8080_trace.Frame
module Discover = I8080_trace.Discover
module Reference = Ovcd_types.Reference

type stats = { cycles : int; tstates : int; diagnostics : Diag.t list }
type capture = { events : Events.t list; frames : (Rk86_clock.t * Frame.t) list; stats : stats }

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

let of_samples ?on_frame b header =
  of_samples ?on_frame ~snapshot:(Profile.cpu_manifest b).snapshot header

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
      ("unsupported", p.unsupported, w.unsupported);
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
          unsupported;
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
            unsupported;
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
              Events.cycle = Rk86_clock.zero;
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
            fill = { Events.cycle = Rk86_clock.zero; buf; field = fill_field; row = fill_row };
            frame = bool frame;
            underrun = bool underrun;
          }
      | _ -> assert false)
    (values tr net clk ~model:"rk86-crtc" roles)

let with_events ?watch ?(on_frame = fun ~cycle:_ _ -> ()) (b : Profile.binding) tr use =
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
          init = init m.snapshot;
          step =
            (fun ~(tick : Trace.tick) ->
              step ?watch ~cycle:(Rk86_clock.of_int tick.index) ~tick:tick.enabled
                ~time:(Ovcd_types.Timestamp.to_int64 tick.time));
          finish = (fun st -> finish ~last:(last st) st);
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

let fold ?watch ?on_frame ~init ~f b tr = with_events ?watch ?on_frame b tr (Seq.fold_left f init)

let run ?watch b tr =
  let frames = ref [] in
  let on_frame ~cycle f = frames := (cycle, f) :: !frames in
  Result.map
    (fun (events, stats) -> { events = List.rev events; frames = List.rev !frames; stats })
    (fold ?watch ~on_frame ~init:[] ~f:(fun acc e -> e :: acc) b tr)
