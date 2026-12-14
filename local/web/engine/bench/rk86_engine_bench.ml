(* A machine that boots and dumps its memory, timed three ways: the engine alone, with the decoding
   of its batches, and under the console's loop. Each figure is the best of [runs]. *)
module Clock = Rk86_clock
module Decode = Rk86_session.Decode
module Inject = Rk86_console_core.Inject

let slice = 160_000
let runs = 3

module Make
    (E : Rk86_session.Engine.S)
    (Env : sig
      val args : string list
      val now_ms : unit -> float
    end) =
struct
  module Loop = Rk86_console_core.Loop.Make (E)

  let engine slices =
    let e = E.create ~tier:Console ~image:"" () in
    for _ = 1 to slices do
      ignore (E.run e ~clocks:slice ())
    done;
    E.close e

  let decode slices =
    let e = E.create ~tier:Console ~image:"" () in
    let d = Decode.create ~resolve:(fun ~sha256 -> failwith sha256) (E.header e) in
    for _ = 1 to slices do
      match Decode.batch d (E.run e ~clocks:slice ()) with Ok _ -> () | Error m -> failwith m
    done;
    E.close e

  let loop slices =
    let l = Loop.create ~slice ~adaptive:false ~now_ms:Env.now_ms () in
    List.iter
      (fun name -> Loop.script l ~at:Clock.zero (Request (Tap (Inject.key name))))
      [ "D"; "0"; ","; "F"; "F"; "F"; "enter" ];
    let until = Clock.of_int (slices * slice) in
    while Clock.O.(Loop.cycle l < until) do
      ignore (Loop.round ~stop_at:until l)
    done;
    if Loop.frames l = 0 then failwith "no frame";
    Loop.close l

  let measure name f slices =
    let time () =
      let start = Env.now_ms () in
      f slices;
      Env.now_ms () -. start
    in
    let best = List.fold_left Float.min Float.infinity (List.init runs (fun _ -> time ())) in
    let clocks = slices * slice in
    Printf.printf "%-7s %d clocks in %.2f s, %.0f clocks/s\n" name clocks (best /. 1000.)
      (float_of_int clocks *. 1000. /. best)

  let main () =
    let slices = match Env.args with [ n ] -> int_of_string n / slice | _ -> 100 in
    measure "engine" engine slices;
    measure "decode" decode slices;
    measure "loop" loop slices
end
