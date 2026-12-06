(* Each clock runs the phases of Cyclesim.cycle itself, to take the outputs between the first and the
   edge: a simulator that keeps both views of its outputs in the same refs (hardcaml_c) shows the
   values after the edge by the time a cycle returns. *)
open Hardcaml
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
  type t = {
    sim : (Bits.t ref Rk86.Top.Simulation.t, Bits.t ref Rk86.Top.O.t) Cyclesim.t;
    i : Bits.t ref Rk86.Top.I.t;
    has_ram : bool;
    read : int array -> unit;
    dense : int array;
    producer : Producer.t;
    mutable cycle : int;
    release : int;  (** the first clock without RESET *)
  }

  let create ~tier ?(watch = Rk86_observe.Observe.Watch.monitor) ~image () =
    let traced s = List.mem Memory.name (Signal.names s) in
    let config = { Cyclesim.Config.default with is_internal_port = Some traced } in
    let sim = B.create ~config (Rk86.Top.create_simulation ?rom:None ?frame_interrupt:None) in
    let words = try Cyclesim.lookup_mem_by_name sim Memory.name with _ -> None in
    Sim.load ~reset:false sim image;
    let i = (Cyclesim.inputs sim).sys in
    {
      sim;
      i;
      has_ram = Option.is_some words;
      read = Dense.reader ~rst_in:i.rst_in (Cyclesim.outputs ~clock_edge:Before sim);
      dense = Array.make (List.length (Samples.roles Samples.Full)) 0;
      producer = Producer.create (Samples.header ~tier ~watch);
      cycle = 0;
      release = Sim.reset_clocks;
    }

  let header t = Producer.header t.producer
  let header_bytes t = Producer.header_bytes t.producer

  let apply t (Engine.Keys { keys; modifiers }) =
    t.i.keyboard.keys := Bits.of_int64 ~width:64 keys;
    Sim.set t.i.keyboard.modifiers modifiers;
    Producer.marker t.producer ~cycle:t.cycle (Keys { applied = t.cycle; keys; modifiers })

  let step t =
    if t.cycle = t.release then Sim.set t.i.rst_in 0;
    Cyclesim.cycle_check t.sim;
    Cyclesim.cycle_before_clock_edge t.sim;
    t.read t.dense;
    Producer.observe t.producer ~cycle:t.cycle t.dense;
    Cyclesim.cycle_at_clock_edge t.sim;
    Cyclesim.cycle_after_clock_edge t.sim;
    t.cycle <- t.cycle + 1

  let run t ~clocks ?(stop = Stop.none) () =
    if clocks < 1 then invalid_arg "Rk86_engine.run: clocks must be at least 1";
    let rec go n =
      step t;
      if n > 1 && not (Producer.stopped t.producer stop) then go (n - 1)
    in
    go clocks;
    Producer.finish t.producer ~end_:t.cycle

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

  let close _ = ()
end
