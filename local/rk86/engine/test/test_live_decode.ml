(* Decode.live_batch against Decode.batch: the same events but the scans, the same fields, and models that
   go on alike. *)
module Clock = Rk86_clock
module Samples = Rk86_observe.Samples
module Events = Rk86_observe.Events
module Analysis = Rk86_observe.Analysis
module Decode = Rk86_engine.Decode
module Stop = Rk86_engine.Stop
module Recorded = Test_retier_decode
module E = Rk86_engine.Cyclesim_engine

let ok = function Ok x -> x | Error m -> failwith m
let check what good = if not good then failwith (what ^ " differ")
let control = function Events.Crtc (Scan _) -> false | _ -> true
let field = function Analysis.Field f -> Some f | _ -> None

(* a batch through a decoder each way, and its fields *)
let both general live data =
  let out = ok (Decode.batch general data) and l = ok (Decode.live_batch live data) in
  check "the events" (List.filter control out.events = l.controls);
  let fields = List.filter_map field out.records in
  check "the fields" (fields = l.fields);
  fields

(* a batch through [batch] of both *)
let after what general live data =
  check what (ok (Decode.batch general data) = ok (Decode.batch live data));
  check (what ^ ": snapshots") (Decode.snapshot general = Decode.snapshot live)

let console = Recorded.header Console
let create h = Decode.create ~resolve:Recorded.images h

(* the recorded run as the tier's stream, cut at these clocks: [(start, end, batch)]. The scans that [lost]
   says by their clocks are not sent. *)
let stream ?(lost = fun _ -> false) tier cuts =
  let _, last = Lazy.force Recorded.run in
  let cuts =
    List.sort_uniq Int.compare (List.filter (fun c -> c > 0 && c < last) cuts) @ [ last ]
  in
  let w = Samples.Writer.create (Recorded.header tier) in
  let out = ref [] and start = ref 0 and left = ref cuts in
  let close_to c =
    while match !left with e :: _ -> c >= e | [] -> false do
      let e = List.hd !left in
      out := (!start, e, Samples.Writer.finish w ~end_:(Clock.of_int e)) :: !out;
      start := e;
      left := List.tl !left
    done
  in
  Recorded.iter (fun entry ->
      close_to (Clock.to_int (Samples.entry_cycle entry));
      match entry with
      | Marker { cycle; marker } -> Samples.Writer.marker w ~cycle marker
      | Record r ->
          let c = Clock.to_int r.cycle in
          (* after a cut the engine of a switch sends its first clock, tagged or not *)
          if (Recorded.sends tier r || c = !start) && not (lost c && r.tags = Samples.tags [ Scan ])
          then Samples.Writer.record w (Recorded.project tier r));
  close_to last;
  List.rev !out

let steps n = List.init (1 + (snd (Lazy.force Recorded.run) / n)) (fun i -> (i + 1) * n)

let%expect_test "the recorded run" =
  List.iter
    (fun size ->
      let general = create console and live = create console in
      let fields =
        List.concat_map (fun (_, _, b) -> both general live b) (stream Console (steps size))
      in
      check "the ends" (Decode.close general = Decode.close live);
      let whole = List.filter (fun (f : Rk86_observe.Raster.frame) -> f.complete) fields in
      Printf.printf "batches of %d: %d fields, %d of them incomplete\n" size (List.length fields)
        (List.length fields - List.length whole))
    [ 160_000; 1_000_003; 40_000 ];
  [%expect
    {|
    batches of 160000: 14 fields, 0 of them incomplete
    batches of 1000003: 14 fields, 0 of them incomplete
    batches of 40000: 14 fields, 0 of them incomplete
    |}]

let%expect_test "two fields in a batch, the second incomplete" =
  let strobe =
    (List.find (fun (s : Recorded.seam) -> s.name = "frame strobe") (Lazy.force Recorded.seams)).c
  in
  let hole c = c > strobe + 150_000 && c < strobe + 160_000 in
  let from = strobe - 100_000 and until = strobe + 400_000 in
  let general = create console and live = create console in
  List.iter
    (fun (start, _, b) ->
      let fields = both general live b in
      if start = from then
        List.iter
          (fun (f : Rk86_observe.Raster.frame) ->
            Printf.printf "%s\n" (if f.complete then "complete" else "incomplete"))
          fields)
    (stream ~lost:hole Console [ from; until ]);
  [%expect {|
    complete
    incomplete
    |}]

(* the share of the records that take the shortcut, in running without RESET or a load *)
let%test_unit "most records take the shortcut" =
  let decoder = Rk86_stream.Observe.of_samples ~snapshot:Fetch_accepted console in
  let short = ref 0 and records = ref 0 in
  List.iter
    (fun (start, _, b) ->
      let ordinary = start >= Recorded.reset_at + 400_000 in
      (match
         Samples.Reader.batch console b ~f:(function
           | Record _ -> if ordinary then incr records
           | Marker _ -> ())
       with
      | Ok _ -> ()
      | Error m -> failwith m);
      match
        Rk86_stream.Observe.live decoder b
          ~settled:(fun () -> true)
          ~scan:(fun _ -> if ordinary then incr short)
          ~event:ignore
      with
      | Ok _ -> ()
      | Error m -> failwith m)
    (stream Console (steps 160_000));
  if !records < 100_000 || !short * 100 < !records * 95 then
    failwith (Printf.sprintf "%d of %d records" !short !records)

let%expect_test "the seams" =
  let seams = Lazy.force Recorded.seams and _, last = Lazy.force Recorded.run in
  let cuts = List.concat_map (fun (s : Recorded.seam) -> [ s.c; min last (s.c + 400_000) ]) seams in
  let batches = stream Console cuts and full = stream Full cuts in
  List.iter
    (fun (s : Recorded.seam) ->
      let general = create console and live = create console in
      let upto = List.filter (fun (_, e, _) -> e <= s.c) batches in
      List.iter (fun (_, _, b) -> ignore (both general live b)) upto;
      let next l = List.filter (fun (b, _, _) -> b >= s.c && b < s.c + 400_000) l in
      (* to the Full tier, from either decoder: the RAM is the models' own matter *)
      let ram = String.make 0x8000 '\x00' in
      let h = Recorded.header Full in
      let g = Decode.retier general h ~ram and l = Decode.retier live h ~ram in
      List.iter (fun (_, _, b) -> after "the full tier" g l b) (next full);
      (* and on in the console tier *)
      List.iter (fun (_, _, b) -> after "the console tier" general live b) (next batches);
      Printf.printf "%s: alike\n" s.name)
    seams;
  [%expect
    {|
    load's RESET rises - 1: alike
    load's RESET rises: alike
    load's RESET rises + 1: alike
    load's RESET falls - 1: alike
    load's RESET falls: alike
    load's RESET falls + 1: alike
    RESET rises - 1: alike
    RESET rises: alike
    RESET rises + 1: alike
    RESET falls - 1: alike
    RESET falls: alike
    RESET falls + 1: alike
    frame strobe: alike
    fill change: alike
    DBIN high: alike
    commit: alike
    after a commit: alike
    HLDA high: alike
    in HLT: alike
    |}]

(* A stop of the injector ends a run one clock after a read of the keyboard, in a field that is being shown. The
   engine runs twice; only the stop differs. *)
let%expect_test "a stop inside a field" =
  let budget = 700_000 in
  let engine () = E.create ~tier:Console ~image:"" () in
  let pair e = (create (E.header e), create (E.header e)) in
  let run (e, (g, l), fields) ?stop clocks =
    let f = both g l (E.run e ~clocks ?stop ()) in
    fields := !fields @ f;
    f
  in
  (* the monitor reads the keyboard all the time: a read well after a frame strobe and before the next *)
  let scout = engine () in
  let d = create (E.header scout) in
  let reads = ref [] and frames = ref [] in
  let upto = 3_500_000 in
  while Clock.to_int (E.cycle scout) < upto do
    List.iter
      (function
        | Events.Ppi { write = false; cycle; _ } -> reads := Clock.to_int cycle :: !reads
        | Crtc (Frame { cycle; _ }) -> frames := Clock.to_int cycle :: !frames
        | _ -> ())
      (ok (Decode.live_batch d (E.run scout ~clocks:160_000 ()))).controls
  done;
  let strobe = List.nth (List.rev !frames) (List.length !frames - 4) in
  let read = List.find (fun c -> c > strobe + 100_000) (List.rev !reads) in
  let from = read - 50 in
  let start () =
    let e = engine () in
    let side = (e, pair e, ref []) in
    while Clock.to_int (E.cycle e) < from do
      ignore (run side (min 160_000 (from - Clock.to_int (E.cycle e))))
    done;
    let _, _, fields = side in
    fields := [];
    side
  in
  let ((armed, _, fields) as a) = start () and ((plain, _, whole) as b) = start () in
  ignore (run a ~stop:(Stop.of_list [ Ppi_read ]) budget);
  let first = Clock.to_int (E.cycle armed) in
  Printf.printf "armed: hit %b, %d clocks after the read, %d fields closed\n"
    (Stop.mem (E.hits armed) Ppi_read)
    (first - read) (List.length !fields);
  ignore (run b budget);
  Printf.printf "not armed: hit %b, the budget %s, %d fields closed\n"
    (Stop.mem (E.hits plain) Ppi_read)
    (if Clock.to_int (E.cycle plain) = from + budget then "spent" else "left")
    (List.length !whole);
  ignore (run a (from + budget - first));
  Printf.printf "on to the same clock: %d fields closed, %s\n" (List.length !fields)
    (if !fields = !whole then "the same" else "OTHERS");
  check "the clocks" (Clock.equal (E.cycle armed) (E.cycle plain));
  E.close armed;
  E.close plain;
  E.close scout;
  [%expect
    {|
    armed: hit true, 1 clocks after the read, 0 fields closed
    not armed: hit false, the budget spent, 2 fields closed
    on to the same clock: 2 fields closed, the same
    |}]
