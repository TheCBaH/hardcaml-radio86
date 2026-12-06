(* A Cyclesim run of the machine as a trace in memory, read as the run goes, so that a long run needs
   no waveform file. The signals are the clock, RESET and every output under the names Vcd.wrap gives
   them, with the same meaning: a master clock's values come with its rising edge. *)
open Hardcaml
module Sim = Rk86.Sim
module In = Hwfrp.In_memory
module Value = Ovcd_types.Value

type _ Effect.t += Emit : Ovcd.Ast.event -> unit Effect.t

(* the events [run] emits, run as they are pulled *)
let generated (run : (Ovcd.Ast.event -> unit) -> unit) : Ovcd.Ast.event Seq.t =
 fun () ->
  Effect.Deep.match_with run
    (fun e -> Effect.perform (Emit e))
    {
      retc = (fun () -> Seq.Nil);
      exnc = raise;
      effc =
        (fun (type a) (eff : a Effect.t) ->
          match eff with
          | Emit e ->
              Some
                (fun (k : (a, _) Effect.Deep.continuation) -> Seq.Cons (e, Effect.Deep.continue k))
          | _ -> None);
    }

let inputs = [ ("clock", 1); ("rst_in", 1) ]
let outputs = Rk86.Top.O.(to_list port_names_and_widths)
let value width v = if width = 1 then Value.Scalar (if v = 0 then B0 else B1) else Value.Int v

(* [run] gets what to call after every cycle of its bench *)
let trace (run : (Sim.t -> unit) -> unit) =
  let vars prefix =
    List.mapi (fun k (name, width) -> In.var ~id:(prefix ^ string_of_int k) ~width name)
  in
  let header =
    In.header [ In.scope "inputs" (vars "i" inputs); In.scope "outputs" (vars "o" outputs) ]
  in
  let signals =
    Array.of_list
      (List.mapi (fun k (_, w) -> ("i" ^ string_of_int k, w)) inputs
      @ List.mapi (fun k (_, w) -> ("o" ^ string_of_int k, w)) outputs)
  in
  let events emit =
    let last = Array.make (Array.length signals) (-1) in
    let change k v =
      if last.(k) <> v then begin
        last.(k) <- v;
        let id, width = signals.(k) in
        emit (In.change ~id (value width v))
      end
    in
    let time = ref 0L in
    let at () =
      emit (In.at !time);
      time := Int64.succ !time
    in
    at ();
    change 0 0;
    run (fun (t : Sim.t) ->
        at ();
        change 0 1;
        change 1 (Sim.get t.i.rst_in);
        List.iteri (fun k r -> change (k + 2) (Sim.get r)) (Rk86.Top.O.to_list t.o);
        at ();
        change 0 0)
  in
  In.trace header (generated events)
