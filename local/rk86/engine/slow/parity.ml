(* The engines against each other: the boundary fixture, the engines on the boot to the first wait
   for a key and ten fields more in both tiers, and the RAM at two checkpoints. *)
module Events = Rk86_observe.Events
module Stop = Rk86_engine.Stop
module Samples = Rk86_observe.Samples

let field_clocks = 320_000

(* the first fetch of the monitor's wait for a key, and the first read of the keyboard that selects a row *)
let landmarks =
  lazy
    (let r = Runs.create ~tier:Console Runs.cyclesim in
     let stop = Stop.of_list [ Watched_fetch; Ppi_read ] in
     let fe63 = ref None and read = ref None in
     while !fe63 = None do
       List.iter
         (function
           | Events.Fetch { cycle; addr = 0xfe63 } when !fe63 = None ->
               fe63 := Some (Rk86_clock.to_int cycle)
           | Events.Ppi { write = false; port = Some 1; pa = Some pa; cycle; _ }
             when !read = None && pa <> 0xff ->
               read := Some (Rk86_clock.to_int cycle)
           | _ -> ())
         (Runs.decode r (r.run ~clocks:(8_000_000 - r.cycle ()) ~stop ()));
       if r.cycle () >= 8_000_000 then failwith "no wait for a key in the boot"
     done;
     match (!fe63, !read) with
     | Some fe63, Some read -> (fe63, read)
     | _ -> failwith "no key scan before the wait for a key")

(* RESET and its release, CPU ticks, and a read of the keyboard that sees its keys from the same clock:
   every engine gives the records of Cyclesim *)
let boundary () =
  let _, read = Lazy.force landmarks in
  let session engine ~keys_at =
    let r = Runs.create ~tier:Full engine in
    let before = Runs.step r ~clocks:keys_at in
    r.keys (-1L);
    let after = Runs.step r ~clocks:(read + 300 - keys_at) in
    before @ after @ Runs.finish r
  in
  let reference = session Runs.cyclesim ~keys_at:read in
  let data events =
    List.find_map
      (function
        | Events.Ppi { write = false; port = Some 1; cycle; data; _ }
          when Rk86_clock.to_int cycle = read ->
            Some data
        | _ -> None)
      events
  in
  let late = session Runs.cyclesim ~keys_at:(read + 1) in
  if data reference = data late then failwith "boundary fixture: the keys do not reach the read";
  List.iter
    (fun ((name, _) as engine) ->
      let events, seconds = Runs.time (fun () -> session engine ~keys_at:read) in
      Runs.same ~what:"boundary fixture" ~reference:"cyclesim" ~other:name reference events;
      Printf.printf "boundary %s: %d events, identical, %.1f s\n%!" name (List.length events)
        seconds)
    [ Runs.c; Runs.verilator; Runs.batched ]

(* RAM bytes to compare: a stride over all of it, the monitor's variables and stack below the screen
   and the first two rows of the screen *)
let sample =
  List.init 330 (fun i -> i * 97 mod Rk86.Ram.words)
  @ List.init 0xd0 (fun i -> 0x7600 + i)
  @ List.init 156 (fun i -> 0x76d0 + i)

let ram_reads r = match r.Runs.ram () with Some ram -> Some (List.map ram sample) | None -> None

let ram_capability checkpoints =
  let cyclesim = List.assoc "cyclesim" checkpoints
  and verilator = List.assoc "verilator" checkpoints
  and batched = List.assoc "batched" checkpoints in
  let c = List.assoc "c" checkpoints in
  if c <> [ None; None ] then failwith "the hardcaml_c engine reads the RAM";
  match (cyclesim, verilator) with
  | [ Some a1; Some a2 ], [ Some b1; Some b2 ] ->
      if batched <> cyclesim then failwith "the RAM of the batched engine differs from Cyclesim's";
      if a1 = a2 then failwith "the RAM did not change between the checkpoints";
      if a1 <> b1 || a2 <> b2 then
        failwith "the RAM of the verilator engine differs from Cyclesim's";
      print_endline
        "ram: cyclesim, verilator and batched equal at two checkpoints, hardcaml_c has none"
  | _ -> failwith "RAM read: cyclesim and verilator must have it"

(* [fields] more than the wait for a key, in batches of [chunk] clocks *)
let engines ~tier ~fields =
  let fe63, _ = Lazy.force landmarks in
  let total = fe63 + 1 + (fields * field_clocks) in
  let chunk = 1_000_000 in
  let rs = List.map (Runs.create ~tier) Runs.all in
  let reference = List.hd rs in
  let checkpoints = List.map (fun (r : Runs.t) -> (r.name, ref [])) rs in
  let done_ = ref 0 and index = ref 0 in
  while !done_ < total do
    let n = min chunk (total - !done_) in
    let batches = List.map (fun r -> Runs.step r ~clocks:n) rs in
    let first = List.hd batches in
    List.iter2
      (fun (r : Runs.t) events ->
        Runs.same ~what:"parity" ~reference:reference.name ~other:r.name first events)
      rs batches;
    done_ := !done_ + n;
    incr index;
    if tier = Samples.Full && (!index = 1 || !index = 3) then
      List.iter
        (fun (r : Runs.t) ->
          let l = List.assoc r.name checkpoints in
          l := ram_reads r :: !l)
        rs
  done;
  let closing = List.map Runs.finish rs in
  List.iter2
    (fun (r : Runs.t) events ->
      Runs.same ~what:"parity end" ~reference:reference.name ~other:r.name (List.hd closing) events)
    rs closing;
  if tier = Samples.Full then ram_capability (List.map (fun (n, l) -> (n, List.rev !l)) checkpoints);
  total

let parity () =
  List.iter
    (fun (label, tier) ->
      let total, seconds = Runs.time (fun () -> engines ~tier ~fields:10) in
      Printf.printf "parity %s tier: %d clocks on %d engines, identical, %.1f s\n%!" label total
        (List.length Runs.all) seconds)
    [ ("console", Samples.Console); ("full", Samples.Full) ]

(* the batches that end at a watched fetch or a read of the keyboard end where Cyclesim's do, with the
   same events *)
let stops () =
  let fe63, _ = Lazy.force landmarks in
  let limit = fe63 + 300_000 in
  let stop = Stop.of_list [ Watched_fetch; Ppi_read ] in
  let session ~tier engine =
    let r = Runs.create ~tier engine in
    let batches = ref [] in
    while r.cycle () < limit do
      let events = Runs.decode r (r.run ~clocks:(limit - r.cycle ()) ~stop ()) in
      batches := (r.cycle (), events) :: !batches
    done;
    List.rev ((r.cycle (), Runs.finish r) :: !batches)
  in
  List.iter
    (fun (label, tier) ->
      let reference = session ~tier Runs.cyclesim in
      let other, seconds = Runs.time (fun () -> session ~tier Runs.batched) in
      if List.length reference <> List.length other then
        failwith "stops: a different number of batches";
      List.iteri
        (fun i ((end_a, a), (end_b, b)) ->
          if end_a <> end_b then
            failwith (Printf.sprintf "stops %s: batch %d ends at %d, not at %d" label i end_b end_a);
          Runs.same
            ~what:(Printf.sprintf "stops %s, batch %d" label i)
            ~reference:"cyclesim" ~other:"batched" a b)
        (List.combine reference other);
      Printf.printf "stops %s tier: %d batches ended at the stops, identical, %.1f s\n%!" label
        (List.length reference) seconds)
    [ ("console", Samples.Console); ("full", Samples.Full) ]
