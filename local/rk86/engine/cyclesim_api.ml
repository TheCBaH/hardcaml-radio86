(* Each clock runs the phases of Cyclesim.cycle itself, to take the outputs between the first and the
   edge: a simulator that keeps both views of its outputs in the same refs (hardcaml_c) shows the
   values after the edge by the time a cycle returns. *)
open Hardcaml
module Clock = Rk86_clock
module Samples = Rk86_observe.Samples
module Sim = Rk86.Sim
module Memory = Rk86.Ram

module type Backend = sig
  val create :
    config:Cyclesim.Config.t ->
    (Signal.t Rk86.Top.Simulation.t -> Signal.t Rk86.Top.O.t) ->
    (Bits.t ref Rk86.Top.Simulation.t, Bits.t ref Rk86.Top.O.t) Cyclesim.t
end

module Make (B : Backend) = struct
  (* the RESET window being run: its clocks, and the image a load writes *)
  type window = {
    start : Clock.t;
    release : Clock.t;
    load : (string * string) option;  (** digest, image *)
  }

  type t = {
    sim : (Bits.t ref Rk86.Top.Simulation.t, Bits.t ref Rk86.Top.O.t) Cyclesim.t;
    i : Bits.t ref Rk86.Top.I.t;
    loader : Bits.t ref Memory.Loader.t;
    has_ram : bool;
    read : int array -> unit;
    dense : int array;
    producer : Producer.t;
    images : sha256:string -> string;
    mutable cycle : Clock.t;
    mutable schedule : Session.Schedule.t;
    mutable window : window option;
    mutable hits : Stop.t;
  }

  let create ~tier ?(watch = Rk86_observe.Observe.Watch.monitor) ?(images = Engine.no_images) ~image
      () =
    let traced s = List.mem Memory.name (Signal.names s) in
    let config = { Cyclesim.Config.default with is_internal_port = Some traced } in
    let sim = B.create ~config (Rk86.Top.create_simulation ?rom:None ?frame_interrupt:None) in
    let words = try Cyclesim.lookup_mem_by_name sim Memory.name with _ -> None in
    Sim.load ~reset:false sim image;
    let i = (Cyclesim.inputs sim).sys in
    {
      sim;
      i;
      loader = (Cyclesim.inputs sim).load;
      has_ram = Option.is_some words;
      read = Dense.reader ~rst_in:i.rst_in (Cyclesim.outputs ~clock_edge:Before sim);
      dense = Array.make (List.length (Samples.roles Samples.Full)) 0;
      producer = Producer.create (Samples.header ~tier ~watch);
      images;
      cycle = Clock.zero;
      schedule = Session.Schedule.initial;
      window = Some { start = Clock.zero; release = Clock.of_int Session.reset_clocks; load = None };
      hits = Stop.none;
    }

  let header t = Producer.header t.producer
  let header_bytes t = Producer.header_bytes t.producer
  let set_tier t tier = Producer.set_tier t.producer tier

  (* RESET and the loader as the window has them in the clock to run *)
  let drive t =
    match t.window with
    | None -> ()
    | Some w ->
        let load k a d =
          Sim.set t.loader.load_en k;
          Sim.set t.loader.load_addr a;
          Sim.set t.loader.load_data d
        in
        if Clock.O.(t.cycle >= w.release) then begin
          Sim.set t.i.rst_in 0;
          Option.iter
            (fun (sha256, _) -> Producer.marker t.producer ~cycle:t.cycle (Load_done { sha256 }))
            w.load;
          t.window <- None
        end
        else
          Option.iter
            (fun (_, image) ->
              let k = Clock.diff t.cycle w.start in
              if k < Session.load_clocks then load 1 k (Char.code image.[k]) else load 0 0 0)
            w.load

  let set_keys t ~keys ~modifiers =
    t.i.keyboard.keys := Bits.of_int64 ~width:64 keys;
    Sim.set t.i.keyboard.modifiers modifiers;
    Producer.marker t.producer ~cycle:t.cycle (Keys { applied = t.cycle; keys; modifiers })

  let open_window t ~marker action load =
    let c = t.cycle in
    Producer.marker t.producer ~cycle:c marker;
    set_keys t ~keys:0L ~modifiers:0;
    Sim.set t.i.rst_in 1;
    t.window <-
      Some { start = c; release = Option.get (Session.Schedule.release action ~at:c); load };
    drive t

  let apply t (action : Session.action) =
    let at = t.cycle in
    match action with
    | Stop | Checkpoint _ -> ()
    | Keys { keys; modifiers } ->
        t.schedule <- Engine.admit t.schedule ~at action;
        set_keys t ~keys ~modifiers
    | Reset ->
        t.schedule <- Engine.admit t.schedule ~at action;
        open_window t ~marker:Reset action None
    | Load { sha256; _ } ->
        let image = Engine.load_image ~images:t.images ~sha256 in
        t.schedule <- Engine.admit t.schedule ~at action;
        open_window t ~marker:(Load_start { sha256 }) action (Some (sha256, image))

  let step t =
    drive t;
    Cyclesim.cycle_check t.sim;
    Cyclesim.cycle_before_clock_edge t.sim;
    t.read t.dense;
    Producer.observe t.producer ~cycle:t.cycle t.dense;
    Cyclesim.cycle_at_clock_edge t.sim;
    Cyclesim.cycle_after_clock_edge t.sim;
    t.cycle <- Clock.add_int t.cycle 1

  let run t ~clocks ?(stop = Stop.none) () =
    if clocks < 1 then invalid_arg "Rk86_engine.run: clocks must be at least 1";
    let rec go n =
      step t;
      if n > 1 && not (Producer.stopped t.producer stop) then go (n - 1)
    in
    go clocks;
    t.hits <- Producer.hits t.producer stop;
    Producer.finish t.producer ~end_:t.cycle

  let hits t = t.hits
  let set_break t addr on = Producer.set_break t.producer addr on
  let cycle t = t.cycle

  (* looked up at each read: a backend that copies the memory on lookup would otherwise show the
     contents of when it was found *)
  let ram t =
    if not t.has_ram then None
    else
      Some
        (fun address ->
          match Cyclesim.lookup_mem_by_name t.sim Memory.name with
          | Some words -> Cyclesim.Memory.to_int words ~address
          | None -> invalid_arg "Rk86_engine.ram")

  let rom _ = None
  let shadowed _ = None
  let close _ = ()
end
