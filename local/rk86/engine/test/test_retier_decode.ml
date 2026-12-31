(* [Decode.retier] at the seams: a decoder switched at clock C says what one of the new tier from boot
   says from C on. The streams are those of one full-tier run: the console tier's records are its
   tagged ones, and a switched stream has a record at C (test_set_tier). *)
module Clock = Rk86_clock
module Samples = Rk86_observe.Samples
module Events = Rk86_observe.Events
module Analysis = Rk86_observe.Analysis
module Session = Rk86_engine.Session
module Decode = Rk86_engine.Decode
module Stop = Rk86_engine.Stop
module Fixture = Rk86_engine_fixture.Fixture
module E = Rk86_engine.Cyclesim_engine

(* hlt *)
let program = "\x76"
let images ~sha256:_ = program
let load_at = 100_000
let reset_at = 600_000
let watch = Rk86_observe.Observe.Watch.monitor
let header tier = Samples.header ~tier ~watch
let full_header = header Full
let at name = Option.get (List.find_index (fun (n, _) -> n = name) full_header.roles)

(* the boot, a load, a RESET, then the monitor's G of the program, which halts *)
let run =
  lazy
    (let e = E.create ~tier:Full ~images ~image:"" () in
     let d = Decode.create ~resolve:images (E.header e) in
     let batches = ref [] in
     let cycle () = Clock.to_int (E.cycle e) in
     let go ?stop c =
       let b = E.run e ~clocks:(c - cycle ()) ?stop () in
       batches := b :: !batches;
       match Decode.batch d b with Ok o -> o.events | Error m -> failwith m
     in
     ignore (go load_at);
     E.apply e (Load { sha256 = Session.digest program; entry = 0 });
     ignore (go reset_at);
     E.apply e Reset;
     let typing = ref [ Fixture.key "G"; Fixture.key "enter" ] and down = ref false in
     let ended = ref None in
     let stop = Stop.of_list [ Watched_fetch ] in
     while !ended = None || cycle () < Option.get !ended do
       List.iter
         (function
           | Events.Fetch { addr = 0xfe63; _ } when (not !down) && !typing <> [] ->
               E.apply e (Keys { keys = List.hd !typing; modifiers = 0 });
               down := true
           | Fetch { addr = 0xfe6a; _ } when !down ->
               E.apply e (Keys { keys = 0L; modifiers = 0 });
               typing := List.tl !typing;
               down := false;
               if !typing = [] then ended := Some (cycle () + 900_000)
           | _ -> ())
         (go ~stop (Option.value !ended ~default:8_000_000))
     done;
     (List.rev !batches, cycle ()))

let iter f =
  List.iter
    (fun b -> match Samples.Reader.batch full_header b ~f with Ok _ -> () | Error m -> failwith m)
    (fst (Lazy.force run))

type seam = { name : string; c : int; window : int }

(* the seams, from the run itself *)
let seams =
  lazy
    (let after = reset_at + 500_000 in
     let found = Hashtbl.create 8 in
     let note name c = if not (Hashtbl.mem found name) then Hashtbl.add found name c in
     let halt = ref None in
     iter (function
       | Samples.Record r ->
           let c = Clock.to_int r.cycle and v n = r.values.(at n) in
           if c >= after then begin
             if Samples.has r.tags Frame then note "frame strobe" c;
             if Samples.has r.tags Fill then note "fill change" c;
             if v "dbin" = 1 then note "DBIN high" c;
             if v "bus_commit" = 1 && v "bus_owner" = 0 then begin
               note "commit" c;
               if v "dbin" = 1 || v "wr_n" = 0 then note "after a commit" (c + 1)
             end;
             if v "hlda" = 1 then note "HLDA high" c
           end;
           if v "sync" = 1 && v "dout_en" = 1 && v "dout" = 0x8a then halt := Some c
       | Marker _ -> ());
     note "in HLT" (Option.get !halt + 2_000);
     let around name c = [ (name ^ " - 1", c - 1); (name, c); (name ^ " + 1", c + 1) ] in
     let resets =
       around "load's RESET rises" load_at
       @ around "load's RESET falls" (load_at + 4 + 32_768)
       @ around "RESET rises" reset_at
       @ around "RESET falls" (reset_at + 4)
     in
     let named name window =
       match Hashtbl.find_opt found name with
       | Some c -> { name; c; window }
       | None -> failwith ("no seam: " ^ name)
     in
     List.map (fun (name, c) -> { name; c; window = 100_000 }) resets
     @ [
         named "frame strobe" 800_000;
         named "fill change" 800_000;
         named "DBIN high" 100_000;
         named "commit" 100_000;
         named "after a commit" 100_000;
         named "HLDA high" 800_000;
         named "in HLT" 100_000;
       ])

type side = {
  mutable d : Decode.t;
  writer : Samples.Writer.t;
  mutable events : Events.t list;  (** newest first *)
  mutable records : Analysis.record list;  (** newest first *)
}

type live = { seam : seam; tier : Samples.tier; side : side; fill : int; mutable first : bool }

let side d writer = { d; writer; events = []; records = [] }

let feed s b =
  match Decode.batch s.d b with
  | Ok o ->
      s.events <- List.rev_append o.events s.events;
      s.records <- List.rev_append o.records s.records
  | Error m -> failwith m

let project tier (r : Samples.record) =
  let names = (header tier).roles in
  { r with values = Array.of_list (List.map (fun (n, _) -> r.values.(at n)) names) }

let sends (tier : Samples.tier) (r : Samples.record) =
  match tier with Full -> true | Console -> r.tags <> 0 || Clock.equal r.cycle Clock.zero

(* the instructions that began at or after [c], but their numbers, and closed well before [e] *)
let instructions ~c ~e events =
  List.filter_map
    (function
      | Events.Cpu { first = Some first; cycle; ev = Instr (Instruction i) }
        when Clock.to_int first >= c && Clock.to_int cycle < e - 2_000 ->
          Some (first, cycle, (i.pc, i.bytes, i.before, i.after, i.epoch, i.complete, i.tstates))
      | _ -> None)
    events

(* every other event of [c] to [e]; the handshake of a switch to full is taken without one *)
let others ~c ~e (tier : Samples.tier) events =
  List.filter
    (fun ev ->
      let at = Clock.to_int (Events.cycle ev) in
      at >= c && at < e
      && match ev with Events.Cpu _ -> false | Dma _ -> not (tier = Full && at = c) | _ -> true)
    events

let records ~c ~e l =
  let inside x = Clock.to_int x >= c && Clock.to_int x < e in
  List.filter
    (function
      | Analysis.Field f -> inside f.cycle
      | Keyboard (Down k) -> inside k.cycle
      | Keyboard (Up k) -> inside k.cycle
      | Vram_write w -> inside w.cycle
      | _ -> false)
    l

let report ~(live : live) ~(reference : side) =
  let { c; window; name } = live.seam and tier = live.tier in
  let e = c + window in
  let got = List.rev live.side.events and want = List.rev reference.events in
  let got_r = List.rev live.side.records and want_r = List.rev reference.records in
  let bad = ref [] in
  let check what ok = if not ok then bad := what :: !bad in
  check "events" (others ~c ~e tier got = others ~c ~e tier want);
  check "instructions" (instructions ~c ~e got = instructions ~c ~e want);
  (* none until a fetch is accepted after the switch: not in HLT *)
  let after (s : Decode.snapshot) = Clock.to_int s.cycle >= c in
  let snapshot =
    Option.bind (Decode.snapshot reference.d) (fun s -> if after s then Some s else None)
  in
  check "snapshot" (Decode.snapshot live.side.d = snapshot);
  check "no instruction compared" (tier = Console || name = "in HLT" || instructions ~c ~e got <> []);
  check "records" (records ~c ~e got_r = records ~c ~e want_r);
  let checks = List.filter_map (function Analysis.Field_check r -> Some r | _ -> None) got_r in
  check "a field filled before the switch was checked"
    (List.for_all (fun (r : Rk86_observe.Dma_feed.report) -> Option.get r.field > live.fill) checks);
  check "a violation"
    (not (List.exists (function Analysis.Bus_owner (Violation _) -> true | _ -> false) got_r));
  let checked = List.length checks in
  Printf.printf "%s, to %s: %s%s\n" name
    (match tier with Full -> "full" | Console -> "console")
    (if !bad = [] then "as from boot" else "DIFFERS in " ^ String.concat ", " (List.rev !bad))
    (if tier = Full && window > 500_000 then
       Printf.sprintf ", %s" (if checked > 0 then "later fields checked" else "no field checked")
     else "")

let%expect_test "a switched decoder says what one of the new tier from boot says" =
  let seams = Lazy.force seams and _, last = Lazy.force run in
  let cuts =
    List.concat_map (fun s -> [ s.c; min last (s.c + s.window) ]) seams
    |> List.filter (fun c -> c > 0)
    |> List.cons last |> List.sort_uniq compare
  in
  let tiers = [ Samples.Full; Console ] in
  let other : Samples.tier -> Samples.tier = function Full -> Console | Console -> Full in
  let ram = Bytes.make Rk86.Ram.words '\000' in
  let ram_at = Hashtbl.create 32 in
  let boot =
    List.map
      (fun t ->
        (t, side (Decode.create ~resolve:images (header t)) (Samples.Writer.create (header t))))
      tiers
  in
  let lives = ref [] and fill = ref 0 and latest = ref None and cuts = ref cuts in
  (* the batches up to [c], then the switches and the ends that are there *)
  let cut c =
    let batch w = Samples.Writer.finish w ~end_:(Clock.of_int c) in
    List.iter (fun (_, s) -> feed s (batch s.writer)) boot;
    List.iter (fun l -> feed l.side (batch l.side.writer)) !lives;
    let ended, going = List.partition (fun l -> c = min last (l.seam.c + l.seam.window)) !lives in
    List.iter (fun l -> report ~live:l ~reference:(List.assoc l.tier boot)) ended;
    lives := going;
    Hashtbl.replace ram_at c (Bytes.to_string ram);
    List.iter
      (fun seam ->
        if seam.c = c then
          List.iter
            (fun tier ->
              let old = List.assoc (other tier) boot in
              let d = Decode.retier old.d (header tier) ~ram:(Bytes.to_string ram) in
              let writer = Samples.Writer.create ~start:(Clock.of_int c) (header tier) in
              lives := !lives @ [ { seam; tier; side = side d writer; fill = !fill; first = true } ])
            tiers)
      seams
  in
  (* a switched stream has a record at its first clock *)
  let force upto =
    List.iter
      (fun l ->
        if l.first && l.seam.c < upto then begin
          l.first <- false;
          let r : Samples.record = Option.get !latest in
          Samples.Writer.record l.side.writer
            (project l.tier { r with cycle = Clock.of_int l.seam.c; tags = 0; fetch = None })
        end)
      !lives
  in
  let rec cut_to c =
    match !cuts with
    | x :: rest when x <= c ->
        force x;
        cut x;
        cuts := rest;
        cut_to c
    | _ -> ()
  in
  iter (fun entry ->
      let c = Clock.to_int (Samples.entry_cycle entry) in
      cut_to c;
      force c;
      match entry with
      | Marker { cycle; marker } -> (
          List.iter (fun (_, s) -> Samples.Writer.marker s.writer ~cycle marker) boot;
          List.iter (fun l -> Samples.Writer.marker l.side.writer ~cycle marker) !lives;
          match marker with
          | Load_done _ ->
              Bytes.fill ram 0 (Bytes.length ram) '\000';
              Bytes.blit_string program 0 ram 0 (String.length program)
          | _ -> ())
      | Record r ->
          latest := Some r;
          List.iter
            (fun (t, s) -> if sends t r then Samples.Writer.record s.writer (project t r))
            boot;
          List.iter
            (fun l ->
              if l.first && c = l.seam.c then begin
                l.first <- false;
                Samples.Writer.record l.side.writer (project l.tier r)
              end
              else if sends l.tier r then Samples.Writer.record l.side.writer (project l.tier r))
            !lives;
          fill := r.values.(at "fill_field");
          let v n = r.values.(at n) in
          if v "bus_commit" = 1 && v "bus_write" = 1 && v "bus_addr" < Bytes.length ram then
            Bytes.set ram (v "bus_addr") (Char.chr (v "bus_data")));
  cut_to last;
  [%expect
    {|
    load's RESET rises - 1, to full: as from boot
    load's RESET rises - 1, to console: as from boot
    load's RESET rises, to full: as from boot
    load's RESET rises, to console: as from boot
    load's RESET rises + 1, to full: as from boot
    load's RESET rises + 1, to console: as from boot
    load's RESET falls - 1, to full: as from boot
    load's RESET falls - 1, to console: as from boot
    load's RESET falls, to full: as from boot
    load's RESET falls, to console: as from boot
    load's RESET falls + 1, to full: as from boot
    load's RESET falls + 1, to console: as from boot
    RESET rises - 1, to full: as from boot
    RESET rises - 1, to console: as from boot
    RESET rises, to full: as from boot
    RESET rises, to console: as from boot
    RESET rises + 1, to full: as from boot
    RESET rises + 1, to console: as from boot
    RESET falls - 1, to full: as from boot
    RESET falls - 1, to console: as from boot
    RESET falls, to full: as from boot
    RESET falls, to console: as from boot
    RESET falls + 1, to full: as from boot
    RESET falls + 1, to console: as from boot
    DBIN high, to full: as from boot
    DBIN high, to console: as from boot
    commit, to full: as from boot
    commit, to console: as from boot
    after a commit, to full: as from boot
    after a commit, to console: as from boot
    HLDA high, to full: as from boot, later fields checked
    HLDA high, to console: as from boot
    fill change, to full: as from boot, later fields checked
    fill change, to console: as from boot
    frame strobe, to full: as from boot, later fields checked
    frame strobe, to console: as from boot
    in HLT, to full: as from boot
    in HLT, to console: as from boot
    |}]
