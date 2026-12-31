(* The sessions the call scripts are recorded from: the calls run on the native engine, so that
   every action has the clock the engine is at. *)
module Clock = Rk86_clock
module Fixture = Rk86_engine_fixture.Fixture
module Samples = Rk86_observe.Samples
module Watch = Rk86_observe.Observe.Watch

type session = {
  exec : Callscript.op -> unit;
  exec_bytes : Callscript.op -> string;  (** What the operation digests. *)
  cycle : unit -> Rk86_clock.t;
  image : string -> string;  (** Writes an image next to the script and gives its name. *)
}

type t = {
  name : string;
  uses : string list;  (** The memory accessors the script reads: [ram], [rom], [shadow]. *)
  cyclesim : bool;  (** Short enough for the Cyclesim engine, which is far slower. *)
  run : session -> unit;
}

let keep tier =
  let full = List.map fst (Samples.roles Samples.Full) in
  List.map
    (fun (name, _) -> Option.get (List.find_index (String.equal name) full))
    (Samples.roles tier)

let create ?(tier = Samples.Console) ?(watch = Watch.monitor) ?image s =
  s.exec (Create { tier; keep = keep tier; watch; image })

let run ?(stop = 0) s clocks = s.exec (Run { clocks; stop })
let times n f = List.iter (fun _ -> f ()) (List.init n Fun.id)
let break s addr on = s.exec (Break { addr; on })
let rom s addr len = s.exec (Rom { addr; len })
let shadowed s = s.exec Shadowed
let ram s addr len = s.exec (Ram { addr; len })
let action ?(b = 0L) s kind a = s.exec (Action { cycle = s.cycle (); kind; a; b })
let keys ?(modifiers = 0) s keys = action s 0 keys ~b:(Int64.of_int modifiers)
let reset s = action s 1 0L
let load s index = action s 2 (Int64.of_int index)

let stage s image =
  s.exec (Stage { sha256 = Rk86_engine.Session.digest image; image = s.image image })

(* the screen and the monitor's variables below it *)
let screen s =
  ram s 0x7600 0xd0;
  ram s Rk86_observe.Vram.base (30 * Rk86_observe.Vram.columns)

(* two seconds of the machine *)
let boot s =
  create s;
  times 32 (fun () -> run s 1_000_000);
  screen s;
  s.exec Close

let boot_full s =
  create ~tier:Full s;
  times 4 (fun () -> run s 100_000);
  screen s;
  s.exec Close

(* runs that end at a watched fetch, at a read of the keyboard or at either, from the cold boot *)
let stops s =
  create s;
  List.iter (fun stop -> times 8 (fun () -> run ~stop s 8_000_000)) [ 1; 2; 3 ];
  run s 8_000_000;
  List.iter (fun stop -> times 8 (fun () -> run ~stop s 2_000_000)) [ 1; 2; 3 ];
  keys s (Fixture.key "A");
  times 8 (fun () -> run ~stop:1 s 2_000_000);
  keys s 0L;
  times 8 (fun () -> run ~stop:3 s 2_000_000);
  s.exec Close

let tier s t = s.exec (Tier { tier = t; keep = keep t })

(* switches both ways: between runs of one clock, with a marker waiting, inside RESET and a load, twice
   at one clock, to the tier it has, and one with a role the engine does not have *)
let tiers s =
  create s;
  run s 100_000;
  tier s Full;
  run s 1;
  run s 20_000;
  tier s Console;
  run s 1;
  run s 100_000;
  keys s (Fixture.key "A");
  tier s Full;
  run s 10_000;
  reset s;
  run s 2;
  tier s Console;
  run s 1;
  run s 10;
  stage s Fixture.program;
  load s 0;
  run s 100;
  tier s Full;
  run s 20_000;
  ram s 0 64;
  tier s Console;
  run s 20_000;
  tier s Full;
  tier s Console;
  run s 1;
  tier s Console;
  run s 1;
  s.exec (Tier { tier = Full; keep = [ 999 ] });
  run s 1_000;
  screen s;
  s.exec Close

(* two images staged and loaded in the other order, with runs that end inside the loads *)
let loads s =
  create s;
  run s 100_000;
  stage s Fixture.program;
  stage s (String.init 0x100 (fun i -> Char.chr (i * 7 land 0xff)));
  load s 1;
  run s 10_000;
  ram s 0 64;
  run s 1;
  ram s 0x2700 64;
  run s 40_000;
  ram s 0 0x100;
  run s 1_000_000;
  load s 0;
  run s 20;
  ram s 0 64;
  run s 100_000;
  ram s 0 0x100;
  s.exec Close

let resets s =
  create s;
  run s 3_000_000;
  screen s;
  reset s;
  times 6 (fun () -> run s 1);
  run s 3_000_000;
  screen s;
  s.exec Close

(* keys of the first and the last bit of the matrix together, then modifiers with a key *)
let chord s =
  create s;
  run s 8_000_000;
  screen s;
  keys s (Int64.logor (Fixture.key "home") (Fixture.key "space"));
  run s 2_000_000;
  screen s;
  keys s 0L;
  run s 1_000_000;
  keys s ~modifiers:3 (Fixture.key "A");
  run s 1_000_000;
  keys s 0L;
  run s 1_000_000;
  screen s;
  s.exec Close

let one_clock s =
  create ~tier:Full s;
  times 64 (fun () -> run s 1);
  keys s (Fixture.key "space");
  times 32 (fun () -> run s 1);
  reset s;
  times 8 (fun () -> run s 1);
  run ~stop:3 s 1;
  s.exec Close

(* a batch that grows the module's memory, a run of more than 32 bits of clocks, and what the calls
   refuse *)
let oversized s =
  create ~tier:Full s;
  run s 2_000_000;
  run ~stop:1 s (1 lsl 33);
  action s 3 0L;
  load s 7;
  ram s 0x7ff0 64;
  run s 1_000;
  s.exec Close

(* the counter moved to just under a clock at which an int of 32 bits wraps, then keys and runs on each
   side of it, and a reset and a load whose releases are past it *)
let seeded boundary s =
  let seed before = s.exec (Seed (Clock.of_int64 (Int64.sub boundary (Int64.of_int before)))) in
  let booted () =
    create s;
    run s 4_000_000
  in
  booted ();
  seed 3;
  keys s (Fixture.key "A");
  run s 2;
  keys s 0L;
  run s 1;
  keys s (Fixture.key "space");
  run s 1;
  keys s 0L;
  run ~stop:3 s 1_000_000;
  run s 1_000_000;
  screen s;
  s.exec Close;
  booted ();
  seed 2;
  reset s;
  times 8 (fun () -> run s 1);
  run s 100_000;
  screen s;
  s.exec Close;
  booted ();
  stage s Fixture.program;
  seed 100;
  load s 0;
  run s 99;
  run s 2;
  run s 40_000;
  ram s 0 64;
  run s 1_000_000;
  s.exec Close

module Stop = Rk86_engine.Stop

let stop_bits kinds = Stop.to_int (Stop.of_list kinds)

(* the clock where the next run begins, as a run from the current one *)
let until s clock =
  let n = clock - Clock.to_int (s.cycle ()) in
  if n > 0 then run s n

(* the opcode fetches of the first [clocks] of a full-tier machine, and for each its first T-state with
   DBIN high: what the decoder says, from a pass of its own that is part of the script *)
let probe s clocks =
  let tier = Samples.Full in
  create ~tier ~watch:[] s;
  let batch = s.exec_bytes (Run { clocks; stop = 0 }) in
  s.exec Close;
  let header = Samples.header ~tier ~watch:[] in
  let feed, _ = Fixture.fold_decode (Rk86_engine.Decode.create ~resolve:Fixture.images header) in
  let fetches = Fixture.fetches (feed batch) in
  let index name = List.find_index (fun (n, _) -> n = name) (Samples.roles tier) |> Option.get in
  let tick = index "tick" and dbin = index "dbin" in
  let seen = ref [] in
  (match
     Samples.Reader.batch header batch ~f:(function
       | Samples.Record r ->
           if r.values.(tick) <> 0 && r.values.(dbin) <> 0 then
             seen := Clock.to_int r.cycle :: !seen
       | Marker _ -> ())
   with
  | Ok _ -> ()
  | Error m -> failwith m);
  let seen = List.rev !seen in
  List.map
    (fun (f : Fixture.fetch) ->
      let first = Clock.to_int f.first in
      (f, List.find (fun c -> c > first) seen))
    fetches

(* the stops a step uses: a T-state, a watched fetch and an accepted one at a break, each on its clock *)
let hits s =
  let f, _ = List.nth (probe s 20_000) 2 in
  let first = Clock.to_int f.first in
  let tick = stop_bits [ Tick ] in
  create ~tier:Full ~watch:[ f.addr ] s;
  break s f.addr true;
  break s 0x10000 true;
  until s first;
  run ~stop:(stop_bits [ Watched_fetch; Tick ]) s 64;
  (* the next tick is nine clocks on: the last clock of a budget of nine *)
  run ~stop:tick s 9;
  run ~stop:tick s 8;
  (* the accepting tick, with its break, in a run of one clock *)
  run ~stop:(stop_bits [ Tick; Accepted_fetch; Break ]) s 1;
  run s 8;
  run ~stop:tick s 1;
  break s f.addr false;
  run ~stop:(stop_bits [ Accepted_fetch; Break ]) s 1_000;
  run ~stop:(stop_bits [ Ppi_read; Frame ]) s 1;
  s.exec Close

(* a fetch cut at its SYNC and where DBIN is seen, with the break enabled on resume, and one that RESET or
   a load abandons after DBIN has been seen *)
let fetch_phase s =
  let f, seen = List.nth (probe s 20_000) 2 in
  let first = Clock.to_int f.first in
  let accepted = stop_bits [ Accepted_fetch; Break ] in
  let split () =
    create ~tier:Full s;
    until s (first + 1);
    break s f.addr true;
    until s seen;
    until s (seen + 1)
  in
  split ();
  run ~stop:accepted s 1_000;
  s.exec Close;
  split ();
  reset s;
  run ~stop:(stop_bits [ Accepted_fetch ]) s 3_000;
  s.exec Close;
  split ();
  stage s Fixture.program;
  load s 0;
  run ~stop:(stop_bits [ Accepted_fetch ]) s 40_000;
  s.exec Close;
  (* the same cut in the console tier, which sends no record for it *)
  create ~watch:[ f.addr ] s;
  until s (first + 1);
  break s f.addr true;
  until s (seen + 1);
  run ~stop:accepted s 1_000;
  s.exec Close

(* the memory of the machine from the cold boot, past the first read of the ROM that ends the shadow, a
   RESET that restores it and a load; then the same runs again with no read in between, whose batches
   must be those of the first *)
let memory s =
  let f, _ = List.nth (probe s 20_000) 2 in
  let accepted = Clock.to_int f.accepted in
  let runs ~reads =
    let read f = if reads then f () else () in
    create ~tier:Full s;
    stage s Fixture.program;
    read (fun () ->
        shadowed s;
        rom s 0 0x800;
        ram s 0 64);
    until s 100;
    read (fun () -> shadowed s);
    until s (accepted + 1);
    read (fun () ->
        shadowed s;
        rom s 0x90 1;
        rom s 0 0x800;
        rom s 0x7f0 0x20;
        rom s 0x800 1;
        ram s 0 64);
    reset s;
    read (fun () -> shadowed s);
    run s 40;
    read (fun () -> shadowed s);
    until s (accepted + 200);
    load s 0;
    read (fun () ->
        shadowed s;
        ram s 0 64);
    run s 40_000;
    read (fun () ->
        shadowed s;
        ram s 0 64;
        rom s 0x90 1);
    run s 1_000;
    s.exec Close
  in
  runs ~reads:true;
  runs ~reads:false

(* the end of a field *)
let field s =
  create s;
  run ~stop:(stop_bits [ Frame ]) s 2_000_000;
  run ~stop:(stop_bits [ Frame ]) s 2_000_000;
  s.exec Close

(* mvi a,a4; sta 8003; lda a000; jmp 0002, started by the monitor's G: an 8255 mode 1 word and a read
   of the ROM disk, over and over, in both tiers *)
let unsupported_program = "\x3e\xa4\x32\x03\x80\x3a\x00\xa0\xc3\x02\x00"

let unsupported s =
  List.iter
    (fun tier ->
      let image = s.image unsupported_program in
      create ~tier ~image s;
      let decoder =
        Rk86_engine.Decode.create ~image:unsupported_program ~resolve:Fixture.images
          (Samples.header ~tier ~watch:Watch.monitor)
      in
      let feed, _ = Fixture.fold_decode decoder in
      let seen = ref false and taken = ref false in
      let observe e =
        match e with
        | Rk86_observe.Events.Fetch { addr; _ } when addr = List.nth Watch.monitor 1 ->
            taken := true
        | _ -> (
            match Rk86_observe.Events.to_text e with
            | Some text when List.mem "unsupported" (String.split_on_char ' ' text) -> seen := true
            | _ -> ())
      in
      let go clocks = List.iter observe (feed (s.exec_bytes (Run { clocks; stop = 0 }))) in
      go 2_500_000;
      (* a key is held until the monitor has it *)
      List.iter
        (fun name ->
          taken := false;
          keys s (Fixture.key name);
          let rec hold n =
            go 250_000;
            if not !taken then
              if n = 0 then failwith ("unsupported: the monitor did not take " ^ name)
              else hold (n - 1)
          in
          hold 16;
          keys s 0L;
          go 500_000)
        [ "G"; "enter" ];
      if not !seen then failwith "unsupported: the program raised no strobe";
      s.exec Close)
    [ Samples.Console; Full ]

(* what the engine alone is timed on *)
let bench s =
  create s;
  run s 16_000_000;
  s.exec Close

let all =
  List.map
    (fun (name, uses, cyclesim, run) -> { name; uses; cyclesim; run })
    [
      ("boot", [ "ram" ], false, boot);
      ("boot_full", [ "ram" ], false, boot_full);
      ("tiers", [ "ram" ], true, tiers);
      ("stops", [], false, stops);
      ("loads", [ "ram" ], false, loads);
      ("resets", [ "ram" ], false, resets);
      ("chord", [ "ram" ], false, chord);
      ("one_clock", [], false, one_clock);
      ("oversized", [ "ram" ], false, oversized);
      ("seed31", [ "ram" ], false, seeded 0x8000_0000L);
      ("seed32", [ "ram" ], false, seeded 0x1_0000_0000L);
      ("hits", [], true, hits);
      ("fetch_phase", [], true, fetch_phase);
      ("memory", [ "ram"; "rom"; "shadow" ], true, memory);
      ("field", [], false, field);
      ("unsupported", [], true, unsupported);
      ("bench", [], false, bench);
    ]
