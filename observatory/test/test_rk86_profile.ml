(* The RK trace profile on the fixture's waveforms. *)
open Rk86_observe
module F = Rk86_fixture

let fixture = Bindings.fixture
let ( // ) = Filename.concat
let read f = In_channel.with_open_bin f In_channel.input_all
let write f s = Out_channel.with_open_bin f (fun oc -> Out_channel.output_string oc s)
let ok = function Ok x -> x | Error l -> failwith (String.concat "\n" l)
let observe ?(binding = fixture) vcd = ok (Observe.run binding (Hwfrp_native.open_file vcd))
let print e = Option.iter print_endline (Events.to_text e)

let commits (r : Observe.capture) =
  List.filter_map
    (function
      | Events.Bus o -> Some o
      | Cpu _ | Ppi _ | Dma _ | Crtc _ | Fetch _ | Reset_release _ | Unsupported _ | Action _ ->
          None)
    r.events

let fold ?baseline outs =
  List.fold_left Commits.Mem_fold.step (Commits.Mem_fold.create ?baseline ()) outs

let byte m a =
  match Commits.Mem_fold.byte m a with Some v -> Printf.sprintf "%02x" v | None -> "~~"

let%expect_test "fixture_binding" =
  let r =
    observe
      (F.vcd (F.reset @ F.fetch ~pc:0 0x77 @ F.write ~pc:1 ~addr:0x2000 0x2a @ F.fetch ~pc:1 0x00))
  in
  (match I8080_trace.Manifest.validate (Profile.cpu_manifest fixture) with
  | Ok () -> print_endline "the CPU part is a valid i8080 manifest"
  | Error l -> List.iter print_endline l);
  Printf.printf "%d master cycles, %d T-states\n" r.stats.cycles r.stats.tstates;
  List.iter print r.events;
  [%expect
    {|
    the CPU part is a valid i8080 manifest
    48 master cycles, 12 T-states
    @0 bus-reset epoch=0
    @3 reset epoch=0 at=0
    @11 commit r a=0000 d=77 cpu epoch=0
    @7-15 xfer fetch       a=0000 d=77 T1-3 waits=0
    @31 commit w a=2000 d=2a cpu epoch=0
    @23-31 xfer mem_write   a=2000 d=2a T5-7 waits=0
    @39 commit r a=0001 d=00 cpu epoch=0
    @35-43 xfer fetch       a=0001 d=00 T8-10 waits=0
    @7-31 instr #0 0000: mov m, a [77] T1-7 7T pc:0000->0001
    @35-43 instr #1 0001: nop [00] T8-10 3T regs=unobserved INCOMPLETE: end of the capture
    @47 end tstates=12 first_t1=1
    |}]

(* the write at 2001 waits in TW; RESET is one master clock between two ticks *)
let reset_rows =
  let driven = { F.idle with pc = 2; a = 0x2001; dout = 0x55; dout_en = true } in
  let tw = F.tstate { driven with wr_n = false; wait = true } in
  let cleared k r = if k > 1 then { F.idle with tick = r.F.tick } else r in
  F.reset @ F.fetch ~pc:0 0x77 @ F.write ~pc:1 ~addr:0x2000 0x2a @ F.fetch ~pc:1 0x77
  @ F.tstate { driven with dout = 0x00; sync = true }
  @ F.tstate driven
  @ List.mapi cleared (F.at 1 (fun r -> { r with reset = true }) tw)
  @ F.fetch ~pc:0 0x77

let%expect_test "reset_between_ticks" =
  let r = observe (F.vcd reset_rows) in
  let off_tick =
    List.exists
      (fun (c, (f : I8080_trace.Frame.t)) -> Rk86_clock.to_int c mod F.period <> F.period - 1)
      r.frames
  in
  Printf.printf "a frame off the tick: %b\n" off_tick;
  List.iter
    (fun e ->
      match e with
      | Events.Bus _ -> print e
      | Cpu { ev = I8080_trace.Events.Bus (Reset _ | Abandoned _); _ } -> print e
      | Cpu _ | Ppi _ | Dma _ | Crtc _ | Fetch _ | Reset_release _ | Unsupported _ | Action _ -> ())
    r.events;
  let m = fold ~baseline:(String.make 0x4000 '\000') (commits r) in
  Printf.printf "image: 2000=%s 2001=%s\n" (byte m 0x2000) (byte m 0x2001);
  [%expect
    {|
    a frame off the tick: false
    @0 bus-reset epoch=0
    @3 reset epoch=0 at=0
    @11 commit r a=0000 d=77 cpu epoch=0
    @31 commit w a=2000 d=2a cpu epoch=0
    @39 commit r a=0001 d=77 cpu epoch=0
    @57 discarded w a=2001 since @56 epoch=0: reset
    @57 bus-reset epoch=1
    @59 reset epoch=1 at=14
    @51-51 abandoned mem_write   a=2001 d=~ T12-12 waits=0: reset
    @67 commit r a=0000 d=77 cpu epoch=1
    image: 2000=2a 2001=00
    |}]

(* the master cycles at which the CPU sampled T-states, and those of the commits *)
let coordinates rows =
  let r = observe (F.vcd rows) in
  List.iter
    (function
      | Events.Bus (Commits.Commit c) as e ->
          let before =
            List.fold_left
              (fun acc (cycle, (f : I8080_trace.Frame.t)) ->
                if cycle <= c.cycle then Some (cycle, f.n) else acc)
              None r.frames
          in
          (match before with
          | Some (cycle, n) ->
              Printf.printf "T-state %s sampled at @%s, commit %d later: " (Rk86_clock.to_string n)
                (Rk86_clock.to_string cycle) (Rk86_clock.diff c.cycle cycle)
          | None -> print_string "before the first T-state: ");
          print e
      | _ -> ())
    r.events

(* a DMA commit one master clock after the sample of a held T-state *)
let%expect_test "event_between_ticks" =
  let held = F.tstate { F.idle with hlda = true } in
  let dma = { F.write = false; addr = 0x76d0; data = 0x41; dma = true } in
  coordinates (F.reset @ held @ F.at 0 (fun r -> { r with commit = Some dma }) held);
  [%expect {| T-state 1 sampled at @7, commit 1 later: @8 commit r a=76d0 d=41 dma epoch=0 |}]

(* the CPU's read-latch edge: the commit and the sample of T2 are the same master clock *)
let%expect_test "event_on_tick" =
  coordinates (F.reset @ F.fetch ~pc:0 0x77);
  [%expect {| T-state 2 sampled at @11, commit 0 later: @11 commit r a=0000 d=77 cpu epoch=0 |}]

(* a write to port A one master clock after a T-state sample, a read of port B on one, each with the
   pins of its clock *)
let%expect_test "ppi_strobes" =
  let held = F.tstate F.idle in
  let write r =
    {
      r with
      F.commit = Some { F.write = true; addr = 0x8000; data = 0xfe; dma = false };
      ppi = { F.idle.ppi with write = true };
    }
  and read r =
    {
      r with
      F.commit = Some { F.write = false; addr = 0x9ffd; data = 0xfb; dma = false };
      ppi = { read = true; write = false; pa = 0xfe; pb = 0xfb; pc = 0xe0 };
    }
  in
  let rows = F.reset @ F.at 0 write held @ F.at (F.period - 1) read held in
  let r = observe (F.vcd rows) in
  List.iter (function (Events.Ppi _ | Bus (Commits.Commit _)) as e -> print e | _ -> ()) r.events;
  List.iter
    (fun e -> match e with Events.Ppi _ -> Option.iter print_endline (Events.to_json e) | _ -> ())
    r.events;
  [%expect
    {|
    @4 commit w a=8000 d=fe cpu epoch=0
    @4 ppi w a d=fe pa=ff pb=ff pc=ff
    @11 commit r a=9ffd d=fb cpu epoch=0
    @11 ppi r b d=fb pa=fe pb=fb pc=e0
    {"ev":"ppi","cycle":4,"write":true,"port":"a","data":"0xfe","pa":"0xff","pb":"0xff","pc":"0xff"}
    {"ev":"ppi","cycle":11,"write":false,"port":"b","data":"0xfb","pa":"0xfe","pb":"0xfb","pc":"0xe0"}
    |}]

(* the DMA handshake gives an event where it changes, between two T-state samples too, and the
   transfer under it is a commit *)
let%expect_test "dma_handshake" =
  let at ?(hlda = true) ?(dack = 0) ?(tc = false) ?(hrq = true) () =
    F.tstate { F.idle with hlda; dma = { hrq; dack; tc } }
  in
  let transfer = { F.write = false; addr = 0x7ff3; data = 0x41; dma = true } in
  let rows =
    F.reset @ at ~hlda:false () @ at () @ at ~dack:4 ()
    @ F.at (F.period - 1) (fun r -> { r with commit = Some transfer }) (at ~dack:4 ~tc:true ())
    @ at ~hrq:false () @ at ~hrq:false ~hlda:false ()
  in
  let r = observe (F.vcd rows) in
  List.iter (function (Events.Dma _ | Bus (Commits.Commit _)) as e -> print e | _ -> ()) r.events;
  List.iter
    (function
      | Events.Dma { tc = Some true; _ } as e -> Option.iter print_endline (Events.to_json e)
      | _ -> ())
    r.events;
  [%expect
    {|
    @4 dma drq=0 hrq=1 hlda=0 dack=0 tc=0
    @8 dma drq=0 hrq=1 hlda=1 dack=0 tc=0
    @12 dma drq=0 hrq=1 hlda=1 dack=4 tc=0
    @16 dma drq=0 hrq=1 hlda=1 dack=4 tc=1
    @19 commit r a=7ff3 d=41 dma epoch=0
    @20 dma drq=0 hrq=0 hlda=1 dack=0 tc=0
    @24 dma drq=0 hrq=0 hlda=0 dack=0 tc=0
    {"ev":"dma","cycle":16,"drq":false,"hrq":true,"hlda":true,"dack":"0x4","tc":true}
    |}]

(* a fill target and the CRTC's strobes between two T-state samples and on one, and its request in the
   handshake *)
let%expect_test "crtc_events" =
  let held = F.tstate F.idle in
  let crtc f r = { r with F.crtc = f r.F.crtc } in
  let target r = { r with F.drq = true; fill_buf = true; fill_field = 3 } in
  let scan r = { (target r) with F.scan = true; field = 2; row = 29; line = 9; column = 77 } in
  let rows =
    F.reset
    @ F.at 0 (crtc target) (List.map (crtc target) held)
    @ F.at 1
        (crtc (fun r -> { (scan r) with char = 0x41; attr = 0x21; video = 0b10110 }))
        (List.map (crtc target) held)
    @ F.at (F.period - 1)
        (crtc (fun r -> { (target r) with frame = true; underrun = true; field = 2 }))
        (List.map (crtc target) held)
  in
  let r = observe (F.vcd rows) in
  List.iter (function (Events.Crtc _ | Dma _) as e -> print e | _ -> ()) r.events;
  List.iter
    (function Events.Crtc _ as e -> Option.iter print_endline (Events.to_json e) | _ -> ())
    r.events;
  [%expect
    {|
    @4 dma drq=1 hrq=0 hlda=0 dack=0 tc=0
    @4 fill buf=1 f=3 r=0
    @9 scan f=2 r=29 l=9 c=77 ch=41 attr=21 lten rvv cursor
    @15 frame f=2 ends
    @15 underrun buf=1 f=3 r=0
    {"ev":"fill","cycle":4,"buf":1,"field":3,"row":0}
    {"ev":"scan","cycle":9,"field":2,"row":29,"line":9,"column":77,"char":"0x41","attr":"0x21","vsp":false,"lten":true,"rvv":true,"hlgt":false,"cursor":true}
    {"ev":"frame","cycle":15,"field":2}
    {"ev":"underrun","cycle":15,"buf":1,"field":3,"row":0}
    |}]

let%expect_test "unsupported_events" =
  let rows = F.reset @ F.at 1 (fun r -> { r with F.unsupported = 0b0101 }) (F.tstate F.idle) in
  let r = observe (F.vcd rows) in
  List.iter
    (function
      | Events.Unsupported _ as e ->
          print e;
          Option.iter print_endline (Events.to_json e)
      | _ -> ())
    r.events;
  [%expect
    {|
    @5 unsupported bus,ppi
    {"ev":"unsupported","cycle":5,"devices":["bus","ppi"]}
    |}]

let%expect_test "pending_at_end" =
  let rows = F.reset @ F.write ~pc:1 ~addr:0x2000 0x2a in
  (* cut before the commit of the write's T3 *)
  let rows = List.filteri (fun i _ -> i < List.length rows - 1) rows in
  let r = observe (F.vcd rows) in
  List.iter print (List.map (fun o -> Events.Bus o) (commits r));
  Printf.printf "2000=%s\n" (byte (fold (commits r)) 0x2000);
  [%expect
    {|
    @0 bus-reset epoch=0
    @14 discarded w a=2000 since @12 epoch=0: end of the capture
    2000=~~
    |}]

(* a read that never commits, and a write whose commit shares its sample with RESET *)
let%expect_test "commit_edges" =
  let uncommitted = List.map (fun r -> { r with F.commit = None }) (F.fetch ~pc:0 0x77) in
  let both =
    List.map
      (fun r -> if r.F.commit = None then r else { r with reset = true })
      (F.write ~pc:1 ~addr:0x2000 0x2a)
  in
  let r = observe (F.vcd (F.reset @ uncommitted @ both @ F.tstate F.idle)) in
  List.iter print (List.map (fun o -> Events.Bus o) (commits r));
  [%expect
    {|
    @0 bus-reset epoch=0
    @12 discarded r a=0000 since @8 epoch=0: the strobe ended without a commit
    @31 commit w a=2000 d=2a cpu epoch=0
    @31 bus-reset epoch=1
    |}]

(* T-states of different lengths: the master cycles of the CPU events are those of their frames *)
let%expect_test "uneven_ticks" =
  let rows = F.reset @ F.fetch ~pc:0 0x77 @ F.write ~pc:1 ~addr:0x2000 0x2a @ F.fetch ~pc:1 0x00 in
  let rec stretch i = function
    | a :: b :: c :: d :: rest ->
        List.init (i * i mod 5) (fun _ -> a) @ (a :: b :: c :: d :: stretch (i + 1) rest)
    | rest -> rest
  in
  let r = observe (F.vcd (stretch 0 rows)) in
  let cycles = List.map (fun (c, _) -> Rk86_clock.to_int c) r.frames in
  print_endline (String.concat " " (List.map string_of_int cycles));
  let at = List.nth cycles in
  List.iter
    (function
      | Events.Cpu { first = Some first; cycle; ev = I8080_trace.Events.Bus (Done c) } ->
          let cycle = Rk86_clock.to_int cycle and first = Rk86_clock.to_int first in
          let t1 = Rk86_clock.to_int c.first and t2 = Rk86_clock.to_int c.last in
          Printf.printf "T%d-%d @%d-%d %b\n" t1 t2 first cycle (first = at t1 && cycle = at t2)
      | _ -> ())
    r.events;
  [%expect
    {|
    3 8 16 24 29 33 38 46 54 59 63 68
    T1-3 @8-24 true
    T5-7 @33-46 true
    T8-10 @54-63 true
    |}]

let%expect_test "mem_fold_unknown" =
  let commit ?addr ?data write =
    Commits.Commit { cycle = Rk86_clock.zero; epoch = 0; write; addr; data; owner = Some Cpu }
  in
  let m = fold ~baseline:"\001\002\003" [ commit ~addr:1 ~data:9 (Some true) ] in
  Printf.printf "%s %s %s %s\n" (byte m 0) (byte m 1) (byte m 2) (byte m 3);
  let step = Commits.Mem_fold.step in
  let m = step m (commit ~addr:0 ~data:7 None) in
  Printf.printf "a transfer of unknown direction: %s %s\n" (byte m 0) (byte m 1);
  let m = step (step m (commit ~data:7 (Some true))) (commit ~addr:2 ~data:4 (Some true)) in
  Printf.printf "after a write to an unknown address: %s %s %s\n" (byte m 0) (byte m 1) (byte m 2);
  [%expect
    {|
    01 09 03 ~~
    a transfer of unknown direction: ~~ 09
    after a write to an unknown address: ~~ ~~ 04
    |}]

let%expect_test "binding_missing_path" =
  let paths = { fixture.paths with bus_addr = "outputs.bus_adr"; hold = "outputs.hold" } in
  let vcd = F.vcd F.reset in
  (match Observe.run { fixture with paths } (Hwfrp_native.open_file vcd) with
  | Ok _ -> print_endline "accepted"
  | Error l -> List.iter print_endline l);
  [%expect
    {|
    binding fixture, role hold: no signal outputs.hold of width 1
    binding fixture, role bus_addr: no signal outputs.bus_adr of width 16
    |}]

let%expect_test "rk86_export_replay" =
  let vcd = F.vcd reset_rows in
  let dir = Filename.temp_dir "rk86" ".export" in
  (match Export.observe ~export:dir fixture ~trace:vcd with
  | Ok s -> Printf.printf "%d master cycles, %d T-states\n" s.cycles s.tstates
  | Error e -> print_endline e);
  print_endline (String.concat " " (List.sort compare (Array.to_list (Sys.readdir dir))));
  let load () =
    match Binding_file.load (dir // "manifest.json") with Ok m -> m | Error e -> failwith e
  in
  let m = load () in
  Printf.printf "binding %s recorded: %b, trace copied: %b\n" m.binding.name (m.binding = fixture)
    (read (dir // (Option.get m.trace).file) = read vcd);
  let replay () =
    match Export.replay ~dir with
    | Ok [] -> print_endline "replay: byte exact"
    | Ok differs -> Printf.printf "replay differs: %s\n" (String.concat " " differs)
    | Error e -> Printf.printf "replay: %s\n" e
  in
  replay ();
  String.split_on_char '\n' (read (dir // "events.jsonl"))
  |> List.filteri (fun i _ -> i < 4)
  |> List.iter print_endline;
  (* replay reads the binding of the bundle, not the compiled one *)
  let record paths =
    write (dir // "manifest.json")
      (Binding_file.to_string { m with binding = { fixture with paths } })
  in
  record { fixture.paths with bus_data = "outputs.dout" };
  replay ();
  record { fixture.paths with bus_data = "outputs.bus_dat" };
  replay ();
  record fixture.paths;
  write (dir // "events.txt") (read (dir // "events.txt") ^ "more\n");
  replay ();
  [%expect
    {|
    76 master cycles, 19 T-states
    events.jsonl events.txt manifest.json trace.vcd
    binding fixture recorded: true, trace copied: true
    replay: byte exact
    {"format":"rk86-events/1","binding":"fixture","profile":"rk86/1"}
    {"ev":"bus_reset","cycle":0,"epoch":0}
    {"ev":"reset","cycle":3,"epoch":0,"at":0}
    {"ev":"commit","cycle":11,"epoch":0,"write":false,"addr":"0x0000","data":"0x77","owner":"cpu"}
    replay differs: events.jsonl events.txt
    replay: binding fixture, role bus_data: no signal outputs.bus_dat of width 8
    replay differs: events.txt
    |}]

let%expect_test "binding_file_profile" =
  let json = Binding_file.to_string { binding = fixture; trace = None } in
  (match Binding_file.of_string json with
  | Ok m -> Printf.printf "round trip: %b\n" (m.binding = fixture && m.trace = None)
  | Error e -> print_endline e);
  (* a file of another profile: one role gone, one of another width, one extra *)
  let edit members =
    List.filter_map
      (fun (((name, _) as n), v) ->
        match name with
        | "bus_owner" -> None
        | "bus_data" ->
            Some
              ( n,
                Jsont.Json.(
                  object'
                    [
                      mem (name "path") (list [ string "outputs"; string "bus_data" ]);
                      mem (name "width") (int 16);
                    ]) )
        | _ -> Some (n, v))
      members
    @ [
        Jsont.Json.(
          mem (name "crtc_row")
            (object' [ mem (name "path") (list []); mem (name "width") (int 8) ]));
      ]
  in
  let changed =
    match Jsont_bytesrw.decode_string Jsont.json json with
    | Ok (Jsont.Object (members, meta)) ->
        Jsont.Object
          ( List.map
              (fun (((name, _) as n), v) ->
                match (name, v) with
                | "roles", Jsont.Object (roles, m) -> (n, Jsont.Object (edit roles, m))
                | _ -> (n, v))
              members,
            meta )
    | _ -> failwith "not an object"
  in
  (match Jsont_bytesrw.encode_string Jsont.json changed with
  | Ok s -> (
      match Binding_file.of_string ~file:"old.json" s with
      | Ok _ -> print_endline "accepted"
      | Error e -> print_endline e)
  | Error e -> print_endline e);
  [%expect
    {|
    round trip: true
    old.json: role bus_data: width 16, the profile has 8; role bus_owner is missing; unknown role crtc_row
    |}]
