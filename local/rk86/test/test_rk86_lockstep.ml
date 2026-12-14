(* The monitor and synthetic programs on the machine, in lockstep with Rivet's model on the RK
   map. Of the monitor nothing printed holds ROM bytes. *)
open Rig
module Lockstep = I8080_trace.Lockstep
module Lockstep_rk86 = Rk86_observe.Lockstep_rk86
module Rk_mem = Rk86_observe.Rk_mem
module Events = Rk86_observe.Events

let lockstep ?plant ?(rom = program) ?(ram = pattern) capture =
  Lockstep_rk86.run ?plant ~rom ~ram capture

(* [detail]: of a divergence on the monitor, only where and what *)
let show ?(detail = true) (r : Lockstep_rk86.report) =
  let l = r.lockstep and c = r.counts in
  Printf.printf "%d agree, %d without registers, %d cut short; %d epoch(s), %d cut by RESET\n"
    l.compared l.partial l.tail r.epochs r.cut;
  Printf.printf "READY waits %d, HOLD %d\n" l.waits l.held;
  Printf.printf "reads: shadow %d, rom %d, ram %d, device %d, open %d\n" c.shadow_reads c.rom_reads
    c.ram_reads c.device_reads c.open_reads;
  Printf.printf "writes: ram %d, device %d; second master: %d reads, %d writes\n" c.ram_writes
    c.device_writes c.master_reads c.master_writes;
  if l.classified <> [] then Printf.printf "classified differences: %d\n" (List.length l.classified);
  Option.iter
    (fun (d : Lockstep.divergence) ->
      if detail then print_endline (Format.asprintf "DIVERGENCE %a" Lockstep.pp_divergence d)
      else Printf.printf "DIVERGENCE at %04x: %s\n" (Option.value d.pc ~default:0) d.what)
    l.divergence;
  match r.ram_differs with
  | None -> print_endline "RAM: as the records leave it"
  | Some (a, _, _) -> Printf.printf "RAM differs at %04x\n" a

(* a 2 KiB ROM with [code] at its start and the [data] bytes at their offsets *)
let rom_with code data =
  String.mapi
    (fun k c -> match List.assoc_opt k data with Some d -> Char.chr d | None -> c)
    (rom code)

let instructions (c : Rk86_observe.Observe.capture) =
  List.filter_map
    (function
      | Events.Cpu { ev = I8080_trace.Events.Instr (Instruction i); _ } -> Some i | _ -> None)
    c.events

(* the monitor sets the DMA controller to refill its screen at 76d0-7ff3, from when the CRTC asks *)
let%expect_test "boot_lockstep" =
  let monitor = Rk86.Roms.monitor and getc = Rk86.Scenario.entry_getc in
  let capture =
    captured ~rom:monitor ~ram:"" (fun t ->
        Rk86.Scenario.boot ~passes:0 t;
        ticks t 40)
  in
  let r = lockstep ~rom:monitor ~ram:"" capture in
  show ~detail:false r;
  (match
     List.find_opt (fun (i : I8080_trace.Instr.t) -> i.pc = Some getc) (instructions capture)
   with
  | Some i ->
      Printf.printf "the first fe63 compared: %b\n" (Rk86_clock.to_int i.idx < r.lockstep.compared)
  | None -> print_endline "fe63 never fetched");
  let boot, pass = expected_writes () in
  let made = List.map (fun (a, d) -> Printf.sprintf "%04x %02x" a d) r.device_writes in
  let listed = List.filteri (fun k _ -> k < List.length made) (boot @ pass) in
  Printf.printf "device writes: %d, of which %d to the first fe63; as listed: %b\n"
    (List.length made) (List.length boot) (made = listed);
  (* the transfers go through the screen in order, over again after TC, and from its start after the
     monitor stops the controller to program it *)
  let next = ref 0x76d0 and tc = ref false and dack = ref 0 in
  let transfers = ref 0 and wraps = ref 0 and stops = ref 0 and wrong = ref 0 in
  List.iter
    (function
      | Events.Dma d ->
          tc := d.tc = Some true;
          dack := Option.value d.dack ~default:(-1)
      | Bus (Commits.Commit { owner = Some Dma; addr = Some a; write; _ }) ->
          incr transfers;
          let last = a = 0x7ff3 in
          if a <> !next || write <> Some false || !dack <> 4 || !tc <> last then incr wrong;
          if last then incr wraps;
          next := if last then 0x76d0 else a + 1
      | Bus (Commits.Commit { addr = Some 0xe008; data = Some 0x80; write = Some true; _ }) ->
          incr stops;
          next := 0x76d0
      | _ -> ())
    capture.events;
  Printf.printf "DMA: %d transfers, %d whole screens, stopped %d times, out of order: %d\n"
    !transfers !wraps !stops !wrong;
  [%expect
    {|
    25460 agree, 0 without registers, 1 cut short; 1 epoch(s), 0 cut by RESET
    READY waits 0, HOLD 48719
    reads: shadow 3, rom 38717, ram 854, device 2099, open 0
    writes: ram 3288, device 123; second master: 12090 reads, 0 writes
    RAM: as the records leave it
    the first fe63 compared: true
    device writes: 123, of which 123 to the first fe63; as listed: true
    DMA: 12090 transfers, 5 whole screens, stopped 2 times, out of order: 0
    |}]

(* under the shadow: a write of a5 to 0040 and a read of it; out of it: 0040 and 0041 read again
     0000 mvi a,a5    0002 sta 0040    0005 lda 0040    0008 jmp f80b
     f80b lda 0040    f80e sta 2000    f811 lda 0041    f814 jmp f814 *)
let shadow_program =
  rom_with
    "\x3e\xa5\x32\x40\x00\x3a\x40\x00\xc3\x0b\xf8\x3a\x40\x00\x32\x00\x20\x3a\x41\x00\xc3\x14\xf8"
    [ (0x40, 0x77); (0x41, 0x66) ]

let%expect_test "shadow_vs_ram" =
  let m = Rk_mem.create ~rom:shadow_program ~ram:pattern () in
  let read what a = Printf.printf "%s: [%04x] %02x\n" what a (Rk_mem.load8 m a) in
  read "out of reset" 0x40;
  ignore (Rk_mem.store8 m 0x40 0xa5 : Rk_mem.t);
  read "after a write" 0x40;
  read "the release" 0xf836;
  read "released" 0x40;
  Rk_mem.reset m;
  read "after a reset" 0x40;
  (* the same on the top, twice round with a RESET between *)
  let capture =
    captured ~rom:shadow_program (fun t ->
        ticks t 120;
        reset t 3;
        ticks t 120)
  in
  print_events capture [ 0x40; 0x41 ];
  show (lockstep ~rom:shadow_program capture);
  [%expect
    {|
    out of reset: [0040] 77
    after a write: [0040] 77
    the release: [f836] 00
    released: [0040] a5
    after a reset: [0040] 77
    @0 bus-reset epoch=0
    @191 commit w a=0040 d=a5 cpu epoch=0
    @173-191 xfer mem_write   a=0040 d=a5 T18-20 waits=0
    @299 commit r a=0040 d=77 cpu epoch=0
    @290-308 xfer mem_read    a=0040 d=77 T31-33 waits=0
    @506 commit r a=0040 d=a5 cpu epoch=0
    @497-515 xfer mem_read    a=0040 d=a5 T54-56 waits=0
    @740 commit r a=0041 d=42 cpu epoch=0
    @731-749 xfer mem_read    a=0041 d=42 T80-82 waits=0
    @1083 bus-reset epoch=1
    @1274 commit w a=0040 d=a5 cpu epoch=1
    @1256-1274 xfer mem_write   a=0040 d=a5 T138-140 waits=0
    @1382 commit r a=0040 d=77 cpu epoch=1
    @1373-1391 xfer mem_read    a=0040 d=77 T151-153 waits=0
    @1589 commit r a=0040 d=a5 cpu epoch=1
    @1580-1598 xfer mem_read    a=0040 d=a5 T174-176 waits=0
    @1823 commit r a=0041 d=42 cpu epoch=1
    @1814-1832 xfer mem_read    a=0041 d=42 T200-202 waits=0
    20 agree, 0 without registers, 1 cut short; 2 epoch(s), 1 cut by RESET
    READY waits 0, HOLD 0
    reads: shadow 24, rom 36, ram 4, device 0, open 0
    writes: ram 4, device 0; second master: 0 reads, 0 writes
    RAM: as the records leave it
    |}]

(* 0000 jmp f803    f803 mvi a,a5    f805 sta f900    f808 lda f900    f80b sta 2000
   f80e jmp f80e *)
let high_write =
  rom_with "\xc3\x03\xf8\x3e\xa5\x32\x00\xf9\x3a\x00\xf9\x32\x00\x20\xc3\x0e\xf8" [ (0x100, 0x3c) ]

let%expect_test "high_write_then_rom_read" =
  let capture = captured ~rom:high_write (fun t -> ticks t 90) in
  print_events capture [ 0xf900; 0x2000 ];
  let r = lockstep ~rom:high_write capture in
  show r;
  List.iter (fun (a, d) -> Printf.printf "device write %04x %02x\n" a d) r.device_writes;
  [%expect
    {|
    @0 bus-reset epoch=0
    @281 commit w a=f900 d=a5 cpu epoch=0
    @263-281 xfer mem_write   a=f900 d=a5 T28-30 waits=0
    @389 commit r a=f900 d=3c cpu epoch=0
    @380-398 xfer mem_read    a=f900 d=3c T41-43 waits=0
    @515 commit w a=2000 d=3c cpu epoch=0
    @497-515 xfer mem_write   a=2000 d=3c T54-56 waits=0
    8 agree, 0 without registers, 1 cut short; 1 epoch(s), 0 cut by RESET
    READY waits 0, HOLD 0
    reads: shadow 3, rom 21, ram 0, device 0, open 0
    writes: ram 1, device 1; second master: 0 reads, 0 writes
    RAM: as the records leave it
    device write f900 a5
    |}]

(* 0000 jmp f003    f003 lda f100    f006 mov b,a    f007 lda f900    f00a cmp b
   f00b jmp f80e    f80e lda e000    f811 lda a000    f814 lda f040    f817 jmp f817 *)
let mirrored =
  rom_with
    "\xc3\x03\xf0\x3a\x00\xf1\x47\x3a\x00\xf9\xb8\xc3\x0e\xf8\x3a\x00\xe0\x3a\x00\xa0\x3a\x40\xf0\xc3\x17\xf8"
    [ (0x40, 0x77); (0x100, 0x3c) ]

let%expect_test "mirror_rom" =
  let m = Rk_mem.create ~rom:mirrored () in
  Printf.printf "both images are the ROM: %b\n"
    (List.for_all
       (fun k ->
         let b = byte mirrored k in
         Rk_mem.load8 m (0xf000 + k) = b && Rk_mem.load8 m (0xf800 + k) = b)
       (List.init 2048 Fun.id));
  let capture = captured ~rom:mirrored (fun t -> ticks t 130) in
  print_events capture [ 0xf100; 0xf900; 0xe000; 0xa000; 0xf040 ];
  show (lockstep ~rom:mirrored capture);
  [%expect
    {|
    both images are the ROM: true
    @0 bus-reset epoch=0
    @209 commit r a=f100 d=3c cpu epoch=0
    @200-218 xfer mem_read    a=f100 d=3c T21-23 waits=0
    @371 commit r a=f900 d=3c cpu epoch=0
    @362-380 xfer mem_read    a=f900 d=3c T39-41 waits=0
    @614 commit r a=e000 d=ff cpu epoch=0
    @605-623 xfer mem_read    a=e000 d=ff T66-68 waits=0
    @731 commit r a=a000 d=ff cpu epoch=0
    @722-740 xfer mem_read    a=a000 d=ff T79-81 waits=0
    @848 commit r a=f040 d=77 cpu epoch=0
    @839-857 xfer mem_read    a=f040 d=77 T92-94 waits=0
    12 agree, 0 without registers, 1 cut short; 1 epoch(s), 0 cut by RESET
    READY waits 0, HOLD 0
    reads: shadow 3, rom 32, ram 0, device 1, open 1
    writes: ram 0, device 0; second master: 0 reads, 0 writes
    RAM: as the records leave it
    |}]

(* 0000 jmp f803    f803 mvi a,ff    f805 adi 01    f807 jmp f807 *)
let carry = rom "\xc3\x03\xf8\x3e\xff\xc6\x01\xc3\x07\xf8"

let%expect_test "planted_carry" =
  let capture = captured ~rom:carry (fun t -> ticks t 60) in
  show (lockstep ~rom:carry capture);
  show (lockstep ~plant:Carry ~rom:carry capture);
  [%expect
    {|
    6 agree, 0 without registers, 1 cut short; 1 epoch(s), 0 cut by RESET
    READY waits 0, HOLD 0
    reads: shadow 3, rom 13, ram 0, device 0, open 0
    writes: ram 0, device 0; second master: 0 reads, 0 writes
    RAM: as the records leave it
    2 agree, 0 without registers, 0 cut short; 1 epoch(s), 0 cut by RESET
    READY waits 0, HOLD 0
    reads: shadow 3, rom 4, ram 0, device 0, open 0
    writes: ram 0, device 0; second master: 0 reads, 0 writes
    DIVERGENCE instruction 2 at f805: reg f: observed 57, model 56 (T18-24, waveform time 1740-2280)
    RAM: as the records leave it
    |}]

(* The monitor's stalled status read, with a second master granted at once: over a thousand READY
   waits, and its HOLD apart from them *)
let%expect_test "status_read_ready_grant_lockstep" =
  let scenario = Rk86.Scenario.status_read_ready_grant and monitor = Rk86.Roms.monitor in
  let capture = captured ~rom:monitor ~ram:scenario.ram (fun t -> scenario.drive t) in
  show ~detail:false (lockstep ~rom:monitor ~ram:scenario.ram capture);
  [%expect
    {|
    17 agree, 0 without registers, 1 cut short; 1 epoch(s), 0 cut by RESET
    READY waits 33232, HOLD 3
    reads: shadow 3, rom 31, ram 0, device 2, open 0
    writes: ram 4, device 7; second master: 1 reads, 1 writes
    RAM: as the records leave it
    |}]

(* HOLD while [program] fetches the last operand byte of lda 2000; the second master writes 77
   there before the CPU reads it *)
let%expect_test "master_write_between_transfers" =
  let capture =
    captured (fun t ->
        let m = t.bench.master in
        until t (fun t -> starts t 0xf808);
        set t.bench.hold 1;
        until t (fun t -> get t.o.pins.hlda = 1);
        set m.owner_dma 1;
        set m.dma_a 0x2000;
        set m.dma_dout 0x77;
        set m.dma_write 1;
        clocks t 1;
        set m.dma_xfer 1;
        clocks t 1;
        set m.dma_xfer 0;
        ticks t 3;
        set m.dma_write 0;
        set m.owner_dma 0;
        set t.bench.hold 0;
        ticks t 40)
  in
  print_events capture [ 0x2000; 0x2001 ];
  show (lockstep capture);
  [%expect
    {|
    @0 bus-reset epoch=0
    @275 commit w a=2000 d=77 dma epoch=0
    @326 commit r a=2000 d=77 cpu epoch=0
    @317-335 xfer mem_read    a=2000 d=77 T34-36 waits=0
    @452 commit w a=2001 d=77 cpu epoch=0
    @434-452 xfer mem_write   a=2001 d=77 T47-49 waits=0
    6 agree, 0 without registers, 1 cut short; 1 epoch(s), 0 cut by RESET
    READY waits 0, HOLD 3
    reads: shadow 3, rom 14, ram 1, device 0, open 0
    writes: ram 2, device 0; second master: 0 reads, 1 writes
    RAM: as the records leave it
    |}]

(* a loop of instructions with long and short cycles:
     0000 jmp f803    f803 lxi sp,7000    f806 lxi h,2040    f809 push h    f80a dad b
     f80b xthl        f80c inr m          f80d shld 2010     f810 call f81c
     f813 in 40       f815 out 41         f817 in 80         f819 jmp f803  f81c ret *)
let long_cycles =
  rom
    "\xc3\x03\xf8\x31\x00\x70\x21\x40\x20\xe5\x09\xe3\x34\x22\x10\x20\xcd\x1c\xf8\xdb\x40\xd3\x41\xdb\x80\xc3\x03\xf8\xc9"

(* HOLD, and READY low, for pulses of many lengths that drift across the loop *)
let pulses (t : Rk86.Sim.t) =
  for k = 0 to 299 do
    ticks t (1 + (k mod 7));
    set t.bench.hold 1;
    if k mod 3 = 0 then set t.bench.ready 0;
    ticks t (1 + (k mod 5));
    set t.bench.ready 1;
    ticks t (k mod 11);
    set t.bench.hold 0
  done

let%expect_test "hold_apart_from_waits" =
  let capture = captured ~rom:long_cycles pulses in
  show (lockstep ~rom:long_cycles capture);
  (* HOLD time is what HLDA shows: without it the same T-states are unaccounted for *)
  let frames =
    List.map
      (fun (c, (f : I8080_trace.Frame.t)) -> (c, { f with hlda = Some false }))
      capture.frames
  in
  let r = lockstep ~rom:long_cycles { capture with frames } in
  Option.iter
    (fun (d : Lockstep.divergence) -> Printf.printf "without HLDA: %s\n" d.what)
    r.lockstep.divergence;
  [%expect
    {|
    171 agree, 0 without registers, 1 cut short; 1 epoch(s), 0 cut by RESET
    READY waits 196, HOLD 1380
    reads: shadow 3, rom 341, ram 78, device 13, open 0
    writes: ram 130, device 0; second master: 0 reads, 0 writes
    classified differences: 13
    RAM: as the records leave it
    without HLDA: tstates
    |}]

(* a RESET right after the write of 2002 commits cuts its instruction; the byte stays *)
let%expect_test "reset_keeps_a_cut_write" =
  let t = Rk86.Sim.create ~rom:program ~ram:pattern () in
  until t (committed ~write:true 0x2002);
  let after = t.cycles in
  let capture =
    captured (fun t ->
        clocks t (after - t.cycles);
        reset t 3;
        ticks t 8)
  in
  show (lockstep capture);
  [%expect
    {|
    5 agree, 0 without registers, 1 cut short; 2 epoch(s), 1 cut by RESET
    READY waits 0, HOLD 0
    reads: shadow 3, rom 11, ram 1, device 0, open 0
    writes: ram 1, device 0; second master: 0 reads, 0 writes
    RAM: as the records leave it
    |}]

(* the capture with the first record [pick] selects replaced by [change] of it *)
let tampered pick change (c : Rk86_observe.Observe.capture) =
  let found = ref false in
  let events =
    List.concat_map
      (function
        | Events.Bus (Commits.Commit x) when (not !found) && pick x ->
            found := true;
            List.map (fun x -> Events.Bus (Commits.Commit x)) (change x)
        | e -> [ e ])
      c.events
  in
  if not !found then failwith "tampered: no such record";
  { c with events }

(* 0000 jmp f803    f803 lxi h,2211    f806 shld c000    f809 lda c001    f80c sta 2000
   f80f jmp f80f *)
let devices = rom "\xc3\x03\xf8\x21\x11\x22\x22\x00\xc0\x3a\x01\xc0\x32\x00\x20\xc3\x0f\xf8"

let%expect_test "records_checked_by_region" =
  let capture = captured ~rom:devices (fun t -> ticks t 90) in
  show (lockstep ~rom:devices capture);
  let at ~write addr (c : Commits.commit) = c.write = Some write && c.addr = Some addr in
  let flip (c : Commits.commit) = [ { c with data = Option.map (( lxor ) 1) c.data } ] in
  let try_ what pick change =
    match (lockstep ~rom:devices (tampered pick change capture)).lockstep.divergence with
    | Some d -> Printf.printf "%s: %s: %s\n" what d.what d.detail
    | None -> Printf.printf "%s: not noticed\n" what
  in
  try_ "a shadow byte" (at ~write:false 0x0001) flip;
  try_ "a ROM byte" (at ~write:false 0xf804) flip;
  try_ "a RAM write" (at ~write:true 0x2000) flip;
  try_ "a device write" (at ~write:true 0xc000) flip;
  try_ "a device read" (at ~write:false 0xc001) flip;
  try_ "a record lost" (at ~write:true 0x2000) (fun _ -> []);
  try_ "a record twice" (at ~write:true 0x2000) (fun c -> [ c; c ]);
  (* the two writes of shld, each recorded at the other's time *)
  let other = ref None in
  List.iter
    (function
      | Events.Bus (Commits.Commit c) when at ~write:true 0xc001 c -> other := Some c | _ -> ())
    capture.events;
  let other = Option.get !other in
  let swapped =
    tampered (at ~write:true 0xc000) (fun c -> [ { other with cycle = c.cycle } ]) capture
    |> tampered
         (fun c -> at ~write:true 0xc001 c && c.cycle = other.cycle)
         (fun c -> [ { c with addr = Some 0xc000; data = Some 0x11 } ])
  in
  Option.iter
    (fun (d : Lockstep.divergence) -> Printf.printf "swapped: %s: %s\n" d.what d.detail)
    (lockstep ~rom:devices swapped).lockstep.divergence;
  [%expect
    {|
    7 agree, 0 without registers, 1 cut short; 1 epoch(s), 0 cut by RESET
    READY waits 0, HOLD 0
    reads: shadow 3, rom 18, ram 0, device 1, open 0
    writes: ram 1, device 2; second master: 0 reads, 0 writes
    RAM: as the records leave it
    a shadow byte: shadow read: recorded 02, model read 0001=03
    a ROM byte: rom read: recorded 10, model read f804=11
    a RAM write: ram write: recorded 4d, model write 2000=4c
    a device write: device write: recorded 10, model write c000=11
    a device read: accesses: observed [read c001=4c], model [read c001=4d]
    a record lost: ram write: no record of the model's write 2000=4c
    a record twice: ram write: a record the model did not make: write 2000=4c
    swapped: device write order: recorded [write c001=22; write c000=11], model [write c000=11; write c001=22]
    |}]

(* the run on a waveform as it is read gives the report of the run on its capture *)
let%expect_test "lockstep_streams" =
  let same ?plant ?(ram = pattern) ~rom drive =
    let file = Filename.temp_file "rk86" ".vcd" in
    Fun.protect
      ~finally:(fun () -> Sys.remove file)
      (fun () ->
        Out_channel.with_open_bin file (fun vcd -> drive (Rk86.Sim.create ~rom ~vcd ~ram ()));
        let binding = Rk86_observe.Bindings.top in
        let trace () = Hwfrp_native.open_file file in
        let ok = function Ok x -> x | Error l -> failwith (String.concat "\n" l) in
        let capture = ok (Rk86_observe.Observe.run binding (trace ())) in
        Lockstep_rk86.run ?plant ~rom ~ram capture
        = ok (Lockstep_rk86.run_trace ?plant ~rom ~ram binding (trace ())))
  in
  Printf.printf "RESET between two epochs: %b\n"
    (same ~rom:shadow_program (fun t ->
         ticks t 120;
         reset t 3;
         ticks t 120));
  Printf.printf "a divergence: %b\n" (same ~plant:Carry ~rom:carry (fun t -> ticks t 60));
  Printf.printf "the boot of the monitor: %b\n"
    (same ~rom:Rk86.Roms.monitor ~ram:"" (fun t ->
         Rk86.Scenario.boot ~passes:0 t;
         ticks t 40));
  [%expect
    {|
    RESET between two epochs: true
    a divergence: true
    the boot of the monitor: true
    |}]
