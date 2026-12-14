(* The clock calls of a decode loop (the next cycle, a comparison) through the virtual library against
   the same on int, and the time of decoding one record of a sample stream, to set them against. *)

module Clock = Rk86_clock
module Samples = Rk86_stream.Samples
module Observe = Rk86_stream.Observe

let deltas = Sys.opaque_identity (Array.init 1024 (fun i -> 1 + (i mod 7)))
let steps = 100_000_000

let best f =
  List.fold_left min infinity
    (List.init 5 (fun _ ->
         let start = Sys.time () in
         f ();
         Sys.time () -. start))

let with_int () =
  let cycle = ref 0 and late = ref 0 and stop = Sys.opaque_identity (steps * 2) in
  for i = 0 to steps - 1 do
    cycle := !cycle + Array.unsafe_get deltas (i land 1023);
    if !cycle >= stop then incr late
  done;
  ignore (Sys.opaque_identity (!cycle + !late))

let with_clock () =
  let cycle = ref Clock.zero and late = ref 0 in
  let stop = Clock.of_int (Sys.opaque_identity (steps * 2)) in
  for i = 0 to steps - 1 do
    cycle := Clock.add_int !cycle (Array.unsafe_get deltas (i land 1023));
    if Clock.O.(!cycle >= stop) then incr late
  done;
  ignore (Sys.opaque_identity (Clock.to_int !cycle + !late))

let records = 200_000

let decode () =
  let header = Samples.header ~tier:Console ~watch:[] in
  let writer = Samples.Writer.create header in
  let values = Array.make (List.length header.roles) 0 in
  for cycle = 0 to records - 1 do
    let cycle = Clock.of_int (cycle * 8) in
    Samples.Writer.record writer { cycle; tags = 0; fetch = None; values }
  done;
  let batch = Samples.Writer.finish writer ~end_:(Clock.of_int (records * 8)) in
  best (fun () ->
      let decoder = Observe.of_samples ~snapshot:Fetch_accepted header in
      ignore (Sys.opaque_identity (Result.get_ok (Observe.decode decoder batch))))

let () =
  let ns seconds n = seconds *. 1e9 /. float_of_int n in
  Printf.printf "int    add and compare: %.2f ns\n" (ns (best with_int) steps);
  Printf.printf "clock  add and compare: %.2f ns\n" (ns (best with_clock) steps);
  Printf.printf "decode, a console record: %.0f ns\n" (ns (decode ()) records)
