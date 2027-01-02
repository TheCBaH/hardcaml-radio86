(* Observe.live against Observe.decode: the same events in the same order, and the same state after every
   batch. The scan callback says which records took the shortcut. *)
module Clock = Rk86_clock
module Events = Rk86_stream.Events
module Observe = Rk86_stream.Observe
module S = Rk86_stream.Samples
module Gen = QCheck2.Gen

let header tier = S.header ~tier ~watch:Observe.Watch.monitor
let console = header Console
let decoder h = Observe.of_samples ~snapshot:Fetch_accepted h

let record ?(tier = S.Console) ?(tags = [ S.Scan ]) ?fetch cycle set =
  let roles = S.roles tier in
  let value (name, _) = Option.value (List.assoc_opt name set) ~default:0 in
  List.iter (fun (name, _) -> if not (List.mem_assoc name roles) then failwith name) set;
  S.Record
    {
      cycle = Clock.of_int cycle;
      tags = S.tags tags;
      fetch;
      values = Array.of_list (List.map value roles);
    }

let marker cycle = S.Marker { cycle = Clock.of_int cycle; marker = Reset }

(* the batch of these entries from [start] to [end_] *)
let batch ?(h = console) ~start ~end_ entries =
  let w = S.Writer.create ~start:(Clock.of_int start) h in
  List.iter
    (function
      | S.Record r -> S.Writer.record w r
      | Marker { cycle; marker } -> S.Writer.marker w ~cycle marker)
    entries;
  S.Writer.finish w ~end_:(Clock.of_int end_)

(* a batch through both: the scans that took the shortcut, and the error if there was one *)
let both ?(settled = true) (general, live) data =
  let expected = Observe.decode general data in
  let seen = ref [] and short = ref 0 in
  let next =
    Observe.live live data
      ~settled:(fun () -> settled)
      ~scan:(fun s ->
        incr short;
        seen := Events.Crtc (Scan s) :: !seen)
      ~event:(fun e -> seen := e :: !seen)
  in
  if not (Clock.equal (Observe.sampled general) (Observe.sampled live)) then
    failwith
      (Printf.sprintf "sampled at %s, expected %s"
         (Clock.to_string (Observe.sampled live))
         (Clock.to_string (Observe.sampled general)));
  (match (expected, next) with
  | Ok (events, n), Ok n' ->
      if n <> n' then failwith "another position";
      if events <> List.rev !seen then failwith "other events"
  | Error m, Error m' -> if m <> m' then failwith ("another error: " ^ m')
  | Ok _, Error m -> failwith ("an error: " ^ m)
  | Error m, Ok _ -> failwith ("no error: " ^ m));
  (!short, Result.fold next ~ok:(fun _ -> None) ~error:Option.some)

let close (general, live) =
  if Observe.close general <> Observe.close live then failwith "another end"

(* the rest of the stream through [decode] of both: the state is the same *)
let after (general, live) data =
  if Observe.decode general data <> Observe.decode live data then failwith "another state"

let pair h = (decoder h, decoder h)

(* random streams: mostly plain scans of a running machine *)

type item =
  | Plain
  | Value of string * int  (** one value other than in a plain scan *)
  | Tags of S.tag list
  | Target of int * int * int
  | Fetched of int
  | In_reset of int  (** so many records *)
  | Mark of bool  (** on the clock of the next record *)

let item =
  let open Gen in
  let disturbed =
    [ "scan"; "rst_in"; "ppi_read"; "ppi_write"; "frame"; "underrun"; "unsupported" ]
    @ [ "fill_buf"; "fill_field"; "fill_row"; "bus_addr"; "ppi_pc" ]
  in
  oneof_weighted
    [
      (40, pure Plain);
      (4, map2 (fun name v -> Value (name, v)) (oneof_list disturbed) (int_bound 1));
      (2, map (fun t -> Tags t) (list_size (int_bound 2) (oneof_list S.[ Scan; Frame; Ppi; Fill ])));
      (1, map3 (fun b f r -> Target (b, f, r)) (int_bound 1) (int_bound 3) (int_bound 3));
      (1, map (fun a -> Fetched a) (oneof_list Observe.Watch.monitor));
      (1, map (fun n -> In_reset n) (int_range 1 3));
      (2, map (fun b -> Mark b) bool);
    ]

let stream =
  let open Gen in
  let* items =
    list_size (int_bound 120) (triple item (oneof_list [ 0; 1; 7; 300 ]) (int_bound 0xff))
  in
  let* cuts = list_size (pure (List.length items + 3)) (int_bound 9) in
  pure (items, cuts)

let entries items =
  let scan n =
    [
      ("scan", 1);
      ("scan_field", n lsr 4);
      ("scan_row", n land 3);
      ("scan_column", n land 0x7f);
      ("scan_char", n lsr 1);
      ("scan_cursor", n land 1);
      ("scan_rvv", (n lsr 2) land 1);
    ]
  in
  let step (cycle, (b, f, r), out) (item, gap, n) =
    let cycle = cycle + gap in
    let fill = [ ("fill_buf", b); ("fill_field", f); ("fill_row", r) ] in
    let one ?tags ?fetch set =
      (cycle + 1, (b, f, r), record ?tags ?fetch cycle (set @ scan n @ fill) :: out)
    in
    match item with
    | Plain -> one []
    | Value (name, v) -> one [ (name, v) ]
    | Tags tags -> one ~tags []
    | Fetched a -> one ~tags:[ Scan; Fetch ] ~fetch:a []
    | Target (b, f, r) ->
        let fill = [ ("fill_buf", b); ("fill_field", f); ("fill_row", r) ] in
        (cycle + 1, (b, f, r), record cycle (scan n @ fill) :: out)
    | In_reset k ->
        ( cycle + k,
          (b, f, r),
          List.rev_append
            (List.init k (fun i -> record (cycle + i) ((("rst_in", 1) :: scan n) @ fill)))
            out )
    | Mark here -> ((cycle + if here then 0 else 1), (b, f, r), marker cycle :: out)
  in
  let _, _, out = List.fold_left step (0, (0, 0, 0), []) items in
  List.rev out

(* the entries in batches of these sizes, each but the last ending where the next begins *)
let rec cut start entries sizes =
  let at = function S.Record r -> Clock.to_int r.cycle | S.Marker m -> Clock.to_int m.cycle in
  match (entries, sizes) with
  | [], _ -> []
  | l, [] ->
      let end_ = at (List.nth l (List.length l - 1)) + 5 in
      [ batch ~start ~end_ l ]
  | l, n :: sizes ->
      let this = List.filteri (fun i _ -> i < n) l and rest = List.filteri (fun i _ -> i >= n) l in
      let end_ =
        match (rest, List.rev this) with
        | e :: _, _ -> at e
        | [], e :: _ -> at e + 5
        | [], [] -> start
      in
      batch ~start ~end_ this :: cut end_ rest sizes

let%test_unit "random streams" =
  let shortcuts = ref 0 and records = ref 0 in
  QCheck2.Test.check_exn
    (QCheck2.Test.make ~name:"live" ~count:1500 stream (fun (items, cuts) ->
         let p = pair console in
         let entries = entries items in
         records := !records + List.length entries;
         List.iter
           (fun data ->
             match both p data with
             | n, None -> shortcuts := !shortcuts + n
             | _, Some m -> failwith m)
           (cut 0 entries cuts);
         close p;
         true));
  (* the generator makes what it is for *)
  if 3 * !shortcuts < !records then
    failwith (Printf.sprintf "%d of %d records took the shortcut" !shortcuts !records)

let scan n = [ ("scan", 1); ("scan_column", n) ]
let plain n = record n (scan n)

(* [show what entries] after a record of the general path: how many scans took the shortcut *)
let show ?settled ?(first = [ plain 0 ]) what entries =
  let p = pair console in
  let short, error = both ?settled p (batch ~start:0 ~end_:100 (first @ entries)) in
  after p
    (batch ~start:100 ~end_:200 [ plain 100; record 101 (("rst_in", 1) :: scan 1); plain 102 ]);
  close p;
  Printf.printf "%s: %d%s\n" what short (match error with Some m -> ", " ^ m | None -> "")

let%expect_test "what takes the shortcut" =
  show "the first record never, a second" [ plain 1 ];
  show "three" [ plain 1; plain 2; plain 3 ];
  show ~settled:false "models that hold something" [ plain 1; plain 2 ];
  List.iter
    (fun (name, v) -> show (name ^ " in a scan record") [ record 1 ((name, v) :: scan 1) ])
    [
      ("scan", 0);
      ("rst_in", 1);
      ("ppi_read", 1);
      ("ppi_write", 1);
      ("frame", 1);
      ("underrun", 1);
      ("unsupported", 1);
      ("unsupported", 8);
      ("fill_buf", 1);
      ("fill_field", 1);
      ("fill_row", 1);
    ];
  List.iter
    (fun (name, tag, set) -> show name [ record ~tags:[ S.Scan; tag ] 1 (set @ scan 1) ])
    [
      ("a scan with a PPI read", S.Ppi, [ ("ppi_read", 1) ]);
      ("a scan with a frame strobe", Frame, [ ("frame", 1) ]);
      ("a scan with a fill change", Fill, [ ("fill_row", 1) ]);
      ("a tag alone", Underrun, []);
    ];
  show "a scan with a fetch" [ record ~tags:[ Scan; Fetch ] ~fetch:0xfe63 1 (scan 1) ];
  show "no tag" [ record ~tags:[] 1 (scan 1) ];
  show "the same fill after its change"
    [ record 1 (("fill_row", 1) :: scan 1); record 2 (("fill_row", 1) :: scan 2) ];
  show "a marker on the clock of a scan" [ plain 1; marker 2; plain 2; plain 3 ];
  show "RESET, then its release as a plain scan"
    [ record 1 (("rst_in", 1) :: scan 1); plain 2; plain 3 ];
  [%expect
    {|
    the first record never, a second: 1
    three: 3
    models that hold something: 0
    scan in a scan record: 0
    rst_in in a scan record: 0
    ppi_read in a scan record: 0
    ppi_write in a scan record: 0
    frame in a scan record: 0
    underrun in a scan record: 0
    unsupported in a scan record: 0
    unsupported in a scan record: 0
    fill_buf in a scan record: 0
    fill_field in a scan record: 0
    fill_row in a scan record: 0
    a scan with a PPI read: 0
    a scan with a frame strobe: 0
    a scan with a fill change: 0
    a tag alone: 0
    a scan with a fetch: 0
    no tag: 0
    the same fill after its change: 1
    a marker on the clock of a scan: 3
    RESET, then its release as a plain scan: 1
    |}]

let%expect_test "batches" =
  let run what h batches =
    let p = pair h in
    let counts = List.map (fun b -> both p b) batches in
    Printf.printf "%s:" what;
    List.iter
      (fun (n, e) -> Printf.printf " %d%s" n (match e with Some m -> " (" ^ m ^ ")" | None -> ""))
      counts;
    Printf.printf "; last record at %s\n" (Clock.to_string (Observe.sampled (snd p)));
    p
  in
  let quiet = batch ~start:10 ~end_:20 [] in
  let first = batch ~start:0 ~end_:10 [ plain 0; plain 1 ] in
  ignore
    (run "empty, then a scan" console
       [ batch ~start:0 ~end_:10 []; batch ~start:10 ~end_:20 [ plain 10; plain 11 ] ]);
  ignore
    (run "the state crosses batches" console
       [ first; quiet; batch ~start:20 ~end_:30 [ plain 20 ] ]);
  ignore
    (run "only markers" console
       [
         first;
         batch ~start:10 ~end_:20 [ marker 10; marker 15 ];
         batch ~start:20 ~end_:30 [ plain 20 ];
       ]);
  (* the release is at the clock of the scan, across an empty batch *)
  let released = batch ~start:20 ~end_:30 [ plain 20; plain 21 ] in
  let held = batch ~start:0 ~end_:10 [ plain 0; record 5 (("rst_in", 1) :: scan 5) ] in
  let p = run "RESET, an empty batch, RESET low" console [ held; quiet; released ] in
  close p;
  let d = decoder console in
  List.iter
    (fun b ->
      ignore
        (Observe.live d b
           ~settled:(fun () -> true)
           ~scan:ignore
           ~event:(function
             | Reset_release { cycle } -> Printf.printf "  released at %s\n" (Clock.to_string cycle)
             | _ -> ())))
    [ held; quiet; released ];
  let p =
    run "silent clocks after a scan" console
      [ batch ~start:0 ~end_:90 [ plain 0; plain 1; plain 7 ] ]
  in
  after p (batch ~start:90 ~end_:95 [ plain 91 ]);
  let whole = batch ~start:0 ~end_:90 [ plain 0; plain 1; plain 7 ] in
  ignore
    (run "the same, cut after the scan" console [ String.sub whole 0 (String.length whole - 2) ]);
  ignore (run "a wrong start" console [ first; batch ~start:11 ~end_:20 [ plain 11; plain 12 ] ]);
  [%expect
    {|
    empty, then a scan: 0 1; last record at 11
    the state crosses batches: 1 0 1; last record at 20
    only markers: 1 0 1; last record at 20
    RESET, an empty batch, RESET low: 0 0 1; last record at 21
      released at 20
    silent clocks after a scan: 2; last record at 7
    the same, cut after the scan: 2 (truncated at byte 97); last record at 7
    a wrong start: 1 2 (the batch begins at clock 11, expected 10); last record at 12
    |}]

let%test_unit "a batch cut at each byte" =
  let data =
    batch ~start:0 ~end_:90
      [ plain 0; plain 1; marker 2; record 3 (("ppi_read", 1) :: scan 3); plain 4 ]
  in
  for n = 0 to String.length data - 1 do
    match both (pair console) (String.sub data 0 n) with
    | _, Some _ -> ()
    | _, None -> failwith (Printf.sprintf "%d bytes were enough" n)
  done

let%expect_test "clocks past 2^31 and 2^32" =
  List.iter
    (fun bits ->
      let edge = Int64.shift_left 1L bits in
      let at n = Clock.of_int64 (Int64.add edge (Int64.of_int n)) in
      let p = pair console in
      (* silent clocks up to just before *)
      let w = S.Writer.create console in
      S.Writer.record w (match plain 0 with Record r -> r | _ -> assert false);
      let data = S.Writer.finish w ~end_:(at (-2)) in
      ignore (both p data);
      let w = S.Writer.create ~start:(at (-2)) console in
      for n = -2 to 3 do
        S.Writer.record w
          (match plain 1 with Record r -> { r with cycle = at n } | _ -> assert false)
      done;
      let short, _ = both p (S.Writer.finish w ~end_:(at 9)) in
      Printf.printf "%d of 6, last %s\n" short (Clock.to_string (Observe.sampled (snd p))))
    [ 31; 32 ];
  [%expect {|
    6 of 6, last 2147483651
    6 of 6, last 4294967299
    |}]

let%test_unit "the field numbers and the other values that have shared options" =
  let p = pair console in
  let set n = [ ("scan", 1); ("scan_field", n); ("scan_char", n land 0x7f); ("bus_addr", n) ] in
  let numbers = [ 255; 256; 65_535; 0; 0; 256; 256; 255; 65_535 ] in
  let records = List.mapi (fun i n -> record i (set n)) numbers in
  let count = List.length records in
  (match both p (batch ~start:0 ~end_:count records) with
  | n, None when n = count - 1 -> ()
  | _ -> failwith "not by the shortcut");
  let seen = ref [] in
  (match
     Observe.live (decoder console)
       (batch ~start:0 ~end_:count records)
       ~settled:(fun () -> true)
       ~scan:(fun s -> seen := s.field :: !seen)
       ~event:(function Crtc (Scan s) -> seen := s.field :: !seen | _ -> ())
   with
  | Ok _ -> ()
  | Error m -> failwith m);
  if List.rev !seen <> List.map Option.some numbers then failwith "other field numbers"

let%test_unit "values past the shared ones" =
  let numbers = [ 1; 255; 256; 511; 65_535; 0 ] in
  let fill i n = record ~tags:[ S.Fill ] i [ ("fill_field", n) ] in
  let data = batch ~start:0 ~end_:9 (plain 0 :: List.mapi (fun i n -> fill (i + 1) n) numbers) in
  match Observe.decode (decoder console) data with
  | Error m -> failwith m
  | Ok (events, _) ->
      let fields =
        List.filter_map (function Events.Crtc (Fill f) -> f.field | _ -> None) events
      in
      if fields <> numbers then
        failwith ("fills of " ^ String.concat " " (List.map string_of_int fields))

let%expect_test "after a change of tier, and other headers" =
  let count h p ~start =
    let n, error =
      both p
        (batch ~h ~start ~end_:(start + 10)
           [ record ~tier:h.S.tier start (scan 1); record ~tier:h.S.tier (start + 1) (scan 2) ])
    in
    Printf.printf " %d%s" n (match error with Some m -> " (" ^ m ^ ")" | None -> "")
  in
  let retier h (a, b) = (Observe.retier a h, Observe.retier b h) in
  let p = pair console in
  count console p ~start:0;
  let p = retier (header Full) p in
  count (header Full) p ~start:10;
  let p = retier console p in
  count console p ~start:20;
  print_newline ();
  (* every other list of roles, the values still those of a plain scan where they were *)
  let roles = S.roles Console in
  let swapped = match roles with a :: b :: c :: l -> a :: c :: b :: l | l -> l in
  let wider = List.map (fun (n, w) -> if n = "ppi_pa" then (n, 7) else (n, w)) roles in
  List.iter
    (fun (what, roles) ->
      let h = { console with roles } in
      let values cycle =
        let value (name, _) = Option.value (List.assoc_opt name (scan 1)) ~default:0 in
        {
          S.cycle = Clock.of_int cycle;
          tags = S.tags [ Scan ];
          fetch = None;
          values = Array.of_list (List.map value roles);
        }
      in
      let n, _ =
        both (pair h) (batch ~h ~start:0 ~end_:9 [ Record (values 0); Record (values 1) ])
      in
      Printf.printf "%s: %d\n" what n)
    [
      ("as reviewed", roles);
      ("one more", roles @ [ ("extra", 1) ]);
      ("two swapped", swapped);
      ("another width", wider);
    ];
  [%expect
    {|
     1 0 1
    as reviewed: 1
    one more: 0
    two swapped: 0
    another width: 0
    |}]
