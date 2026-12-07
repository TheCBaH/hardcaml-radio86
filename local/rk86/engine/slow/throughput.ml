(* The benchmark of each engine in each tier, its summary, and the summaries through the same check CI runs. *)
module Bench = Rk86_engine.Bench
module Samples = Rk86_observe.Samples

let clocks = 16_000_000

let write ~out summary =
  let fail what = failwith (Printf.sprintf "%s: %s" summary.Rk86_summary.case what) in
  (match Rk86_summary.to_string summary with
  | Ok line -> if Rk86_summary.of_string line <> Some summary then fail "not read back as written"
  | Error m -> fail m);
  match Rk86_summary.write ~out summary with Ok () -> () | Error m -> fail m

let run ~out ~summary_check ~checker =
  List.iter
    (fun (name, engine) ->
      List.iter
        (fun tier ->
          let result = Bench.run engine ~tier ~clocks in
          let engine_clocks, clocks_s, records_s = Bench.rates result in
          Printf.printf
            "bench %s %s: %d clocks, %.0f clocks/s, %.0f with decoding, %.0f records/s\n%!" name
            (Bench.tier_name tier) result.clocks engine_clocks clocks_s records_s;
          write ~out (Bench.summary ~engine:name ~tier result))
        [ Samples.Full; Console ])
    [ Runs.cyclesim; Runs.c; Runs.verilator; Runs.batched ];
  Unix.putenv "SUMMARY_CHECKER" (Unix.realpath checker);
  if Sys.command (Filename.quote_command summary_check [ out ]) <> 0 then
    failwith "summary-check.sh rejected the summaries"
