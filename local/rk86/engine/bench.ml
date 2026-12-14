module Samples = Rk86_observe.Samples

type t = { clocks : int; records : int; engine_ns : int; decode_ns : int }

(* what an input slice of the console runs *)
let slice = 250_000
let now_ns () = int_of_float (Unix.gettimeofday () *. 1e9)

let timed f =
  let start = now_ns () in
  let v = f () in
  (v, now_ns () - start)

let run (module E : Engine.S) ~tier ~clocks =
  let e = E.create ~tier ~image:"" () in
  let header = E.header e in
  let decoder = Rk86_observe.Observe.of_samples Rk86_observe.Bindings.top header in
  let records = ref 0 and engine_ns = ref 0 and decode_ns = ref 0 in
  let cycle () = Rk86_clock.to_int (E.cycle e) in
  while cycle () < clocks do
    let batch, ns = timed (fun () -> E.run e ~clocks:(min slice (clocks - cycle ())) ()) in
    engine_ns := !engine_ns + ns;
    (match
       Samples.Reader.batch header batch ~f:(function Samples.Record _ -> incr records | _ -> ())
     with
    | Ok _ -> ()
    | Error m -> failwith ("Bench.run: " ^ m));
    let decoded, ns = timed (fun () -> Rk86_observe.Observe.decode decoder batch) in
    decode_ns := !decode_ns + ns;
    match decoded with Ok _ -> () | Error m -> failwith ("Bench.run: " ^ m)
  done;
  let clocks = cycle () in
  E.close e;
  { clocks; records = !records; engine_ns = !engine_ns; decode_ns = !decode_ns }

let tier_name : Samples.tier -> string = function Full -> "full" | Console -> "console"

let summary ~engine ~tier t : Rk86_summary.t =
  {
    case = Printf.sprintf "console_bench_%s_%s" engine (tier_name tier);
    counts =
      [
        ("clocks", t.clocks);
        ("decode_ns", t.decode_ns);
        ("engine_ns", t.engine_ns);
        ("records", t.records);
      ];
    matched = true;
    ranges = [];
  }

let rates t =
  let per ns n = float_of_int n *. 1e9 /. float_of_int (max 1 ns) in
  (per t.engine_ns t.clocks, per (t.engine_ns + t.decode_ns) t.clocks, per t.engine_ns t.records)
