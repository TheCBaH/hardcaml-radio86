(* The Cyclesim engine's sample stream against the waveform path (Rig.observe, which gives hwfrp
   what Vcd.wrap would), over the boot to the monitor's first wait for a key and one field more. *)
open Hardcaml
module Clock = Rk86_clock
module Samples = Rk86_observe.Samples
module Observe = Rk86_observe.Observe
module Events = Rk86_observe.Events
module Stop = Rk86_engine.Stop
module Producer = Rk86_engine.Producer
module Dense = Rk86_engine.Dense
module E = Rk86_engine.Cyclesim_engine
module Sim = Rk86.Sim

let binding = Rk86_observe.Bindings.top
let watch = Observe.Watch.monitor

(* what a decoder makes of [batches], to the end of the stream *)
let decode header batches =
  let d = Observe.of_samples binding header in
  let events =
    List.concat_map
      (fun b ->
        match Observe.decode d b with Ok (l, _) -> l | Error e -> failwith ("decode: " ^ e))
      batches
  in
  events @ Observe.close d

let show e =
  match Events.to_text e with
  | Some t -> t
  | None -> Printf.sprintf "@%s (no text)" (Clock.to_string (Events.cycle e))

let same what a b =
  let rec go k = function
    | x :: xs, y :: ys -> if x = y then go (k + 1) (xs, ys) else Some (k, show x, show y)
    | [], [] -> None
    | x :: _, [] -> Some (k, show x, "(end)")
    | [], y :: _ -> Some (k, "(end)", show y)
  in
  match go 0 (a, b) with
  | None -> Printf.printf "%s: %d events, identical\n" what (List.length a)
  | Some (k, x, y) -> Printf.printf "%s: differ at %d\n  %s\n  %s\n" what k x y

let without_actions = List.filter (function Events.Action _ -> false | _ -> true)

(* a field is 16 MHz / 50 Hz at most: a margin of more *)
let field_clocks = 400_000

type stopped = {
  header : Samples.header;
  batches : string list;
  events : Events.t list;
  fe63 : int;  (** the first fetch of the monitor's wait for a key *)
  last : int;  (** the clocks run *)
  read : int * int;  (** the first clock a key would change, and what that read gave *)
}

(* runs that end at every watched fetch and PPI read, to a field after the first wait for a key *)
let stopped =
  lazy
    (let e = E.create ~tier:Console ~image:"" () in
     let d = Observe.of_samples binding (E.header e) in
     let stop = Stop.of_list [ Watched_fetch; Ppi_read ] in
     let batches = ref [] and events = ref [] in
     let limit = ref 4_000_000 and fe63 = ref None and read = ref None in
     let cycle () = Clock.to_int (E.cycle e) in
     while cycle () < !limit do
       let b = E.run e ~clocks:(!limit - cycle ()) ~stop () in
       batches := b :: !batches;
       match Observe.decode d b with
       | Error m -> failwith m
       | Ok (l, _) ->
           events := List.rev_append l !events;
           List.iter
             (function
               | Events.Fetch { cycle; addr = 0xfe63 } when !fe63 = None ->
                   fe63 := Some (Clock.to_int cycle);
                   limit := Clock.to_int cycle + 1 + field_clocks
               | Events.Ppi
                   { write = false; port = Some 1; pa = Some pa; data = Some data; cycle; _ }
                 when !read = None && pa <> 0xff ->
                   read := Some (Clock.to_int cycle, data)
               | _ -> ())
             l
     done;
     let events = List.rev_append !events (Observe.close d) in
     match (!fe63, !read) with
     | Some fe63, Some read ->
         { header = E.header e; batches = List.rev !batches; events; fe63; last = cycle (); read }
     | _ -> failwith "no wait for a key, or no key scan after it")

let unstopped tier =
  lazy
    (let s = Lazy.force stopped in
     let e = E.create ~tier ~image:"" () in
     let b = E.run e ~clocks:s.last () in
     (e, decode (E.header e) [ b ]))

let full = unstopped Full
let console = unstopped Console

let reference =
  lazy
    (let s = Lazy.force stopped in
     let ram = ref [||] in
     let events, _ =
       Rk86_live.Rig.observe ~watch ~init:[]
         ~f:(fun acc e -> e :: acc)
         (fun (t : Sim.t) ->
           while t.cycles < s.last do
             Sim.cycle t
           done;
           ram := Array.init Rk86.Ram.words (Sim.ram_byte t))
     in
     (List.rev events, !ram))

let%expect_test "boot_and_key_scan" =
  let s = Lazy.force stopped in
  Printf.printf "first wait for a key at %d, run to %d, a key scan read at %d (%02x)\n" s.fe63
    s.last (fst s.read) (snd s.read);
  [%expect {| first wait for a key at 1957449, run to 2357450, a key scan read at 433902 (ff) |}]

let%expect_test "stream_against_hwfrp" =
  let _, events = Lazy.force full in
  same "full tier, engine against Rig.observe" (without_actions events) (fst (Lazy.force reference));
  [%expect {| full tier, engine against Rig.observe: 420709 events, identical |}]

let%expect_test "ram_read" =
  let e, _ = Lazy.force full in
  let ram = Option.get (E.ram e) and expected = snd (Lazy.force reference) in
  let wrong = ref 0 in
  Array.iteri (fun a b -> if ram a <> b then incr wrong) expected;
  Printf.printf "%d bytes differ of %d\n" !wrong (Array.length expected);
  [%expect {| 0 bytes differ of 32768 |}]

(* what the console tier reports of the full tier's events *)
let console_kind = function
  | Events.Crtc _ | Ppi _ | Bus (Reset _) | Reset_release _ | Fetch _ | Action _ -> true
  | _ -> false

(* the console tier has no CPU pipeline: its end event is empty *)
let without_cpu = List.filter (function Events.Cpu _ -> false | _ -> true)

let%expect_test "tier_projection" =
  let _, full = Lazy.force full and _, console = Lazy.force console in
  same "console events, the full tier's filtered" (List.filter console_kind full)
    (without_cpu console);
  let scans =
    List.filter_map (function Events.Crtc (Scan s) -> Some s.cycle | _ -> None) full
    |> List.to_seq
    |> Seq.fold_left
         (fun m c ->
           Hashtbl.replace m c ();
           m)
         (Hashtbl.create 1024)
  in
  let both =
    List.filter (function Events.Fetch f -> Hashtbl.mem scans f.cycle | _ -> false) full
  in
  Printf.printf "fetches on a scan strobe: %b\n" (both <> []);
  [%expect
    {|
    console events, the full tier's filtered: 173584 events, identical
    fetches on a scan strobe: true
    |}]

let%expect_test "stops" =
  let s = Lazy.force stopped in
  let _, console = Lazy.force console in
  same "stopped runs, the unstopped run's events" s.events console;
  let index name = Option.get (List.find_index (fun (n, _) -> n = name) s.header.roles) in
  let ppi_read = index "ppi_read" in
  let n = List.length s.batches in
  let bad = ref 0 and ends = ref 0 in
  List.iteri
    (fun k b ->
      let entries = ref [] in
      match Samples.Reader.batch s.header b ~f:(fun e -> entries := e :: !entries) with
      | Error m -> failwith m
      | Ok { end_; _ } -> (
          let stops (r : Samples.record) = Samples.has r.tags Fetch || r.values.(ppi_read) <> 0 in
          let records =
            List.filter_map (function Samples.Record r -> Some r | _ -> None) !entries
          in
          match records with
          | last :: before ->
              if k < n - 1 then begin
                incr ends;
                if
                  Clock.to_int last.cycle <> Clock.to_int end_ - 1
                  || (not (stops last))
                  || List.exists stops before
                then incr bad
              end
          | [] -> if k < n - 1 then incr bad))
    s.batches;
  Printf.printf "%d batches, %d ended by a stop, %d not at the clock after the first\n" n !ends !bad;
  [%expect
    {|
    stopped runs, the unstopped run's events: 173585 events, identical
    429 batches, 428 ended by a stop, 0 not at the clock after the first
    |}]

(* the boundary of the engine's clocks: RESET asserted and released, the first CPU clocks, and a PPI
   read whose key input changes on the clock of the read *)

let roles = Samples.roles Samples.Full

let index name =
  match List.find_index (fun (n, _) -> n = name) roles with
  | Some i -> i
  | None -> failwith ("no role " ^ name)

let all_keys = -1L

(* the values of the roles at the clocks [ks], from the waveform path's Sim *)
let sim_clocks ~press ks =
  let want = Hashtbl.create 128 and table = Hashtbl.create 128 in
  List.iter (fun k -> Hashtbl.replace want k ()) ks;
  let reader = ref None in
  let on_cycle (t : Sim.t) =
    if t.cycles = press then t.i.keyboard.keys := Bits.of_int64 ~width:64 all_keys;
    let k = t.cycles - 1 in
    if Hashtbl.mem want k then begin
      let read =
        match !reader with
        | Some r -> r
        | None ->
            let r = Dense.reader ~rst_in:t.i.rst_in t.o in
            reader := Some r;
            r
      in
      let d = Array.make (List.length roles) 0 in
      read d;
      Hashtbl.replace table k d
    end
  in
  let t = Sim.create ~on_cycle () in
  while t.cycles <= List.fold_left max 0 ks do
    Sim.cycle t
  done;
  table

(* the values at [ks] from a stream of the full tier: a clock not sent holds the last sent *)
let stream_clocks header batches ks =
  let table = Hashtbl.create 128 and pending = ref (List.sort compare ks) and cur = ref None in
  let rec fill upto =
    match !pending with
    | k :: rest when k < upto ->
        Option.iter (Hashtbl.replace table k) !cur;
        pending := rest;
        fill upto
    | _ -> ()
  in
  List.iter
    (fun b ->
      match
        Samples.Reader.batch header b ~f:(function
          | Samples.Record r ->
              fill (Clock.to_int r.cycle);
              cur := Some r.values
          | Marker _ -> ())
      with
      | Ok _ -> ()
      | Error m -> failwith m)
    batches;
  fill max_int;
  table

let%expect_test "boundary" =
  let s = Lazy.force stopped in
  let c, keyless = s.read in
  let ks = List.init 24 Fun.id @ List.init 48 (fun k -> c - 8 + k) in
  let sim = sim_clocks ~press:c ks in
  let e = E.create ~tier:Full ~image:"" () in
  let first = E.run e ~clocks:c () in
  E.apply e (Keys { keys = all_keys; modifiers = 0 });
  let second = E.run e ~clocks:40 () in
  let engine = stream_clocks (E.header e) [ first; second ] ks in
  let differ = List.filter (fun k -> Hashtbl.find_opt sim k <> Hashtbl.find_opt engine k) ks in
  Printf.printf "%d clocks compared, %d differ\n" (List.length ks) (List.length differ);
  let at k name = (Hashtbl.find sim k).(index name) in
  Printf.printf "RESET falls at %d; a PPI read at %d, %b; the key changes its data: %b\n"
    (List.find (fun k -> at k "rst_in" = 0) ks)
    c
    (at c "ppi_read" = 1)
    (at c "bus_data" <> keyless);
  let marked = ref [] in
  ignore
    (Samples.Reader.batch (E.header e) second ~f:(function
      | Samples.Marker { cycle; marker = Keys { applied; _ } } ->
          marked := (Clock.to_int cycle, Clock.to_int applied) :: !marked
      | _ -> ()));
  List.iter
    (fun (cycle, applied) -> Printf.printf "marker at %d, applied %d\n" cycle applied)
    !marked;
  [%expect
    {|
    72 clocks compared, 0 differ
    RESET falls at 4; a PPI read at 433902, true; the key changes its data: true
    marker at 433902, applied 433902
    |}]

(* records made by hand: the cases the boot does not reach *)

let synthetic tier ~levels ~pulses ~last =
  let p = Producer.create (Samples.header ~tier ~watch) in
  let state = Array.make (List.length roles) 0 in
  let levels = ref levels in
  for cycle = 0 to last do
    let rec step () =
      match !levels with
      | (at, sets) :: rest when at <= cycle ->
          List.iter (fun (n, v) -> state.(index n) <- v) sets;
          levels := rest;
          step ()
      | _ -> ()
    in
    step ();
    let d = Array.copy state in
    List.iter
      (fun (at, sets) -> if at = cycle then List.iter (fun (n, v) -> d.(index n) <- v) sets)
      pulses;
    Producer.observe p ~cycle:(Clock.of_int cycle) d
  done;
  let b = Producer.finish p ~end_:(Clock.of_int (last + 1)) in
  decode (Producer.header p) [ b ]

let fetch_t1 ~tick ~a = [ ("tick", tick); ("sync", 1); ("dout_en", 1); ("dout", 0xa2); ("a", a) ]

let%expect_test "projection_by_hand" =
  let levels =
    [
      (0, [ ("rst_in", 1) ]);
      (4, [ ("rst_in", 0) ]);
      (20, [ ("rst_in", 1) ]);
      (24, [ ("rst_in", 0) ]);
    ]
  and pulses =
    [
      (12, [ ("scan", 1); ("scan_field", 2); ("scan_row", 3); ("scan_char", 65) ]);
      (40, [ ("scan", 1); ("scan_field", 0) ]);
      (50, ("scan", 1) :: fetch_t1 ~tick:1 ~a:0xfe63);
      (60, fetch_t1 ~tick:0 ~a:0xfe63);
      (70, fetch_t1 ~tick:1 ~a:0x1234);
      (80, [ ("ppi_read", 1); ("bus_addr", 1) ]);
    ]
  in
  let full = synthetic Full ~levels ~pulses ~last:100
  and console = synthetic Console ~levels ~pulses ~last:100 in
  same "console events, the full tier's filtered" (List.filter console_kind full)
    (without_cpu console);
  let releases =
    List.filter_map
      (function Events.Reset_release r -> Some (Clock.to_int r.cycle) | _ -> None)
      console
  in
  let fetches =
    List.filter_map
      (function Events.Fetch f -> Some (Clock.to_int f.cycle, f.addr) | _ -> None)
      console
  in
  Printf.printf "releases %s; fetches %s\n"
    (String.concat "," (List.map string_of_int releases))
    (String.concat "," (List.map (fun (c, a) -> Printf.sprintf "%d:%04x" c a) fetches));
  [%expect
    {|
    console events, the full tier's filtered: 9 events, identical
    releases 4,24; fetches 50:fe63
    |}]

let%expect_test "header_and_ram_read" =
  let e = E.create ~tier:Console ~image:"" () in
  (match Samples.Reader.header (E.header_bytes e) with
  | Ok (h, n) ->
      Printf.printf "header %b, whole %b\n" (h = E.header e) (n = String.length (E.header_bytes e))
  | Error m -> print_endline m);
  Printf.printf "cycle %s, ram %b\n" (Clock.to_string (E.cycle e)) (Option.is_some (E.ram e));
  let t = Sim.create ~ram_read:false () in
  (match Sim.ram_byte t 0 with
  | _ -> print_endline "read"
  | exception Invalid_argument _ -> print_endline "Sim without ram_read: no RAM read");
  [%expect
    {|
    header true, whole true
    cycle 0, ram true
    Sim without ram_read: no RAM read
    |}]
