(* Gate 3 of the loadable build, the video path: the dots the circuit shifts out, with the font read
   from the memory that the loader wrote. A program assembled with Rivet writes every code of the font
   into the screen buffer, and the dots of the field after it (video_dot where video_dot_ce is high, by
   the clock) must be those of the constant-ROM circuit at the cold start, after RESET and after a tape
   is loaded. With a font of zeros the same run must differ. The dots are font bytes: only counts and
   verdicts are printed, and the exit status says whether they held. *)
open Rk86_loadable_bench.Bench
module Asm = Rivet_i8080_asm

let screen = 0x76d0
let columns = 78

(* codes 00-7F, in order, from the cell at [row] of the screen *)
let glyphs ~row =
  let open Asm.Items in
  let items =
    [
      lxi hl (screen + (row * columns));
      mvi a 0;
      label "next";
      mov m a;
      inx hl;
      inr a;
      cpi 0x80;
      jnz_e (symbol "next");
      label "done";
      jmp_e (symbol "done");
    ]
  in
  match Asm.Program.assemble ~origin:0 items with
  | Ok image -> image.bytes
  | Error e ->
      failwith (Rivet_foundation.Diagnostic.render_all (Rivet_foundation.Diag.diagnostics e))

(* the tape file of a program at 0000, and the RAM image the monitor's loader makes of it *)
let tape_image program =
  let be16 n = String.init 2 (fun i -> Char.chr ((n lsr (8 * (1 - i))) land 0xff)) in
  let file =
    be16 0
    ^ be16 (String.length program - 1)
    ^ program ^ "\x00\xe6"
    ^ be16 (Rk86.Tape.checksum program)
  in
  match Rk86.Tape.parse file with Ok tape -> Rk86.Tape.image tape | Error e -> failwith e

let key name =
  match Rk86.Keyboard.find name with Some (Matrix k) -> 1 lsl k | _ -> failwith ("no key " ^ name)

let entry_getc = Rk86.Scenario.entry_getc
let divide = Rk86.Top.cpu_divide

let fetch t =
  if get t.o.obs_tick = 1 && get t.o.pins.sync = 1 && get t.o.pins.dout = 0xa2 then
    Some (get t.o.pins.a)
  else None

let until ?(budget = 4_000_000) t stop =
  let rec go n =
    if n = 0 then failwith "Test_dots.until: budget";
    cycle t;
    if not (stop ()) then go (n - 1)
  in
  go budget

(* a key held as the monitor needs it, then let go *)
let press t name =
  set t.sys.keyboard.keys (key name);
  clocks t (Rk86.Keyboard.hold * divide);
  set t.sys.keyboard.keys 0;
  clocks t (Rk86.Keyboard.gap * divide)

(* a byte for each clock of the window: 0 no dot, 1 a dark dot, 2 a lit one *)
let window = 600_000

let record t =
  Bytes.init window (fun _ ->
      cycle t;
      if get t.o.video.dot_ce = 0 then '\000' else if get t.o.video.dot = 1 then '\002' else '\001')

type phase = { dots : Bytes.t; screen_ok : bool }

(* from the monitor's first wait for a key: G and Return, the program, and the field after it *)
let run_program t ~row =
  until t (fun () -> fetch t = Some entry_getc);
  press t "G";
  set t.sys.keyboard.keys (key "enter");
  until t (fun () -> fetch t = Some 0);
  set t.sys.keyboard.keys 0;
  clocks t 100_000;
  let screen_ok =
    List.for_all
      (fun code -> byte t Rk86.Ram.name (screen + (row * columns) + code) = code)
      (List.init 128 Fun.id)
  in
  until t (fun () -> get t.o.obs_frame = 1);
  { dots = record t; screen_ok }

let reset t =
  set t.sys.rst_in 1;
  clocks t Rk86_spec.Reset.clocks;
  set t.sys.rst_in 0

(* the three runs: the cold start, RESET with the RAM kept, a tape loaded under RESET *)
let phases ?(count = 3) t ~roms =
  let first = glyphs ~row:20 and second = glyphs ~row:22 in
  start ~ram:first ?roms t;
  let a = run_program t ~row:20 in
  if count = 1 then [ a ]
  else begin
    reset t;
    let b = run_program t ~row:20 in
    write_ram t (tape_image second);
    clocks t Rk86_spec.Reset.clocks;
    set t.sys.rst_in 0;
    [ a; b; run_program t ~row:22 ]
  end

let zeros = String.make 1024 '\000'

(* the three benches run side by side: each is its own simulator *)
let results =
  lazy
    (let constant = create ~loadable:false ()
     and loadable = create ~loadable:true ()
     and bare = create ~loadable:true () in
     let run f = Domain.spawn f in
     let a = run (fun () -> phases constant ~roms:None)
     and b = run (fun () -> phases loadable ~roms:(Some (Rk86.Roms.monitor, Rk86.Roms.font)))
     and c = run (fun () -> phases ~count:1 bare ~roms:(Some (Rk86.Roms.monitor, zeros))) in
     (Domain.join a, Domain.join b, Domain.join c))

let count p dots = Bytes.fold_left (fun n c -> if p c then n + 1 else n) 0 dots
let failed = ref false

let verdict what ok =
  Printf.printf "%s: %b\n" what ok;
  if not ok then failed := true

let () =
  let constant, loadable, bare = Lazy.force results in
  List.iter2
    (fun name ((r : phase), (l : phase)) ->
      Printf.printf "%s: %d dots, %d lit\n" name
        (count (fun c -> c <> '\000') r.dots)
        (count (fun c -> c = '\002') r.dots);
      verdict (name ^ ", the screen holds the codes") (r.screen_ok && l.screen_ok);
      verdict (name ^ ", the dots are the constant build's") (Bytes.equal r.dots l.dots))
    [ "cold start"; "after RESET"; "after a tape" ]
    (List.combine constant loadable);
  let dots n = (List.nth constant n).dots in
  verdict "RESET keeps the screen" (Bytes.equal (dots 0) (dots 1));
  verdict "a tape moves it" (not (Bytes.equal (dots 0) (dots 2)));
  let r = dots 0 and z = (List.hd bare).dots in
  let differ = ref 0 and dimmer = ref 0 in
  Bytes.iteri
    (fun i c ->
      if c <> Bytes.get z i then incr differ;
      if c = '\002' && Bytes.get z i <> '\002' then incr dimmer)
    r;
  verdict "a font of zeros changes the dots" (!differ > 0);
  verdict "and lights every dot the font does" (!dimmer = 0);
  verdict "on the same dot clocks" (count (fun c -> c <> '\000') r = count (fun c -> c <> '\000') z);
  if !failed then exit 1
