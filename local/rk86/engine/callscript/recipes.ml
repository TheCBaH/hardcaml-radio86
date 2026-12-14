(* The sessions the call scripts are recorded from: the calls run on the native engine, so that
   every action has the clock the engine is at. *)
module Clock = Rk86_clock
module Fixture = Rk86_engine_fixture.Fixture
module Samples = Rk86_observe.Samples
module Watch = Rk86_observe.Observe.Watch

type session = {
  exec : Callscript.op -> unit;
  cycle : unit -> Rk86_clock.t;
  image : string -> string;  (** Writes an image next to the script and gives its name. *)
}

type t = { name : string; run : session -> unit }

let keep tier =
  let full = List.map fst (Samples.roles Samples.Full) in
  List.map
    (fun (name, _) -> Option.get (List.find_index (String.equal name) full))
    (Samples.roles tier)

let create ?(tier = Samples.Console) ?image s =
  s.exec (Create { tier; keep = keep tier; watch = Watch.monitor; image })

let run ?(stop = 0) s clocks = s.exec (Run { clocks; stop })
let times n f = List.iter (fun _ -> f ()) (List.init n Fun.id)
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

(* what the engine alone is timed on *)
let bench s =
  create s;
  run s 16_000_000;
  s.exec Close

let all =
  List.map
    (fun (name, run) -> { name; run })
    [
      ("boot", boot);
      ("boot_full", boot_full);
      ("stops", stops);
      ("loads", loads);
      ("resets", resets);
      ("chord", chord);
      ("one_clock", one_clock);
      ("oversized", oversized);
      ("seed31", seeded 0x8000_0000L);
      ("seed32", seeded 0x1_0000_0000L);
      ("bench", bench);
    ]
