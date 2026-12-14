(* The machine ({!Rk86.Top}): its bus under a synthetic program, checked in Cyclesim and in the waveform read
   back through the trace profile. *)
open Rig

(* stretches the machine cycle that starts at [addr] by holding READY low; [also] sets what else *)
let stretch ?(also = ignore) (t : Sim.t) addr =
  until t (fun t -> starts t addr);
  set t.bench.ready 0;
  also t;
  ticks t 4;
  set t.bench.ready 1

let%expect_test "preload_survives_reset" =
  let t = Sim.create ~rom:program ~ram:pattern () in
  let intact () =
    List.for_all (fun a -> Sim.ram_byte t a = byte pattern a) (List.init Rk86.Ram.words Fun.id)
  in
  Printf.printf "loaded: %b\n" (intact ());
  let writes = ref 0 in
  let each t = match commit t with Some c when c.write -> incr writes | _ -> () in
  until ~each t (committed ~write:false 0xf806);
  reset ~each t 3;
  Printf.printf "after a reset: %b\n" (intact ());
  until ~each t (committed ~write:false 0x2000);
  let c = Option.get (commit t) in
  Printf.printf "read 2000: %02x, loaded %02x, %d writes before it\n" c.data (byte pattern 0x2000)
    !writes;
  [%expect
    {|
    loaded: true
    after a reset: true
    read 2000: 21, loaded 21, 0 writes before it
    |}]

(* the master cycle of the commit of the write of 5a to 2002 *)
let commit_cycle () =
  let t = Sim.create ~rom:program ~ram:pattern () in
  until t (committed ~write:true 0x2002);
  t.cycles - 1

let both what (t : Sim.t) capture =
  Printf.printf "%s: [2002] %02x, replayed %02x\n" what (Sim.ram_byte t 0x2002)
    (replayed capture 0x2002)

let%expect_test "write_commit_cut" =
  let c = commit_cycle () in
  List.iter
    (fun (what, cycles) ->
      let t, capture = observed (fun t -> clocks t (cycles - t.cycles)) in
      both what t capture;
      print_events capture [ 0x2002 ])
    [ ("cut before the commit", c); ("cut after it", c + 1) ];
  [%expect
    {|
    cut before the commit: [2002] 23, replayed 23
    @0 bus-reset epoch=0
    @604 discarded w a=2002 since @597 epoch=0: end of the capture
    @587-587 abandoned mem_write   a=2002 d=~ T64-64 waits=0: end of the capture
    cut after it: [2002] 5a, replayed 5a
    @0 bus-reset epoch=0
    @605 commit w a=2002 d=5a cpu epoch=0
    @587-605 abandoned mem_write   a=2002 d=5a T64-66 waits=0: end of the capture
    |}]

let%expect_test "write_commit_reset" =
  let c = commit_cycle () in
  List.iter
    (fun (what, before) ->
      let t, capture =
        observed (fun t ->
            clocks t (before - t.cycles);
            reset t 3;
            clocks t 20)
      in
      both what t capture;
      print_events capture [ 0x2002 ])
    [ ("reset right after the commit", c + 1); ("reset on the commit's clock", c) ];
  [%expect
    {|
    reset right after the commit: [2002] 5a, replayed 5a
    @0 bus-reset epoch=0
    @605 commit w a=2002 d=5a cpu epoch=0
    @606 bus-reset epoch=1
    @587-605 abandoned mem_write   a=2002 d=5a T64-66 waits=0: reset
    reset on the commit's clock: [2002] 23, replayed 23
    @0 bus-reset epoch=0
    @605 discarded w a=2002 since @597 epoch=0: reset
    @605 bus-reset epoch=1
    @587-587 abandoned mem_write   a=2002 d=~ T64-64 waits=0: reset
    |}]

let%expect_test "stretched_access" =
  let t, capture =
    observed (fun t ->
        stretch t 0x2000;
        stretch t 0x2002;
        ticks t 4)
  in
  both "after" t capture;
  print_events capture [ 0x2000; 0x2001; 0x2002 ];
  [%expect
    {|
    after: [2002] 5a, replayed 5a
    @0 bus-reset epoch=0
    @326 commit r a=2000 d=21 cpu epoch=0
    @290-335 xfer mem_read    a=2000 d=21 T31-36 waits=3
    @452 commit w a=2001 d=21 cpu epoch=0
    @434-452 xfer mem_write   a=2001 d=21 T47-49 waits=0
    @659 commit w a=2002 d=5a cpu epoch=0
    @614-659 xfer mem_write   a=2002 d=5a T67-72 waits=3
    |}]

(* A second master that takes the bus once the core grants it: it reads 3000, writes 3001, keeps the
   bus for [hold_for] more master clocks, then gives it and HOLD back. *)
let second_master ?(hold_for = 30) (t : Sim.t) =
  let m = t.bench.master in
  until t (fun t -> get t.o.pins.hlda = 1);
  set m.owner_dma 1;
  set m.dma_a 0x3000;
  set m.dma_read 1;
  clocks t 2;
  set m.dma_xfer 1;
  clocks t 1;
  set m.dma_xfer 0;
  set m.dma_read 0;
  set m.dma_write 1;
  set m.dma_a 0x3001;
  set m.dma_dout 0x77;
  clocks t 1;
  set m.dma_xfer 1;
  clocks t 1;
  set m.dma_xfer 0;
  clocks t hold_for;
  set m.dma_write 0;
  set m.owner_dma 0;
  set t.bench.hold 0

let%expect_test "hold_in_wait" =
  let hold (t : Sim.t) = set t.bench.hold 1 in
  let t, capture =
    observed (fun t ->
        List.iter
          (fun addr ->
            stretch ~also:hold t addr;
            second_master t)
          [ 0x2000; 0x2002 ];
        ticks t 4)
  in
  Printf.printf "[3001] %02x, replayed %02x\n" (Sim.ram_byte t 0x3001) (replayed capture 0x3001);
  both "after" t capture;
  print_events capture [ 0x2000; 0x2002; 0x3000; 0x3001 ];
  [%expect
    {|
    [3001] 77, replayed 77
    after: [2002] 5a, replayed 5a
    @0 bus-reset epoch=0
    @326 commit r a=2000 d=21 cpu epoch=0
    @330 commit r a=3000 d=31 dma epoch=0
    @332 commit w a=3001 d=77 dma epoch=0
    @290-335 xfer mem_read    a=2000 d=21 T31-36 waits=3
    @695 commit w a=2002 d=5a cpu epoch=0
    @699 commit r a=3000 d=31 dma epoch=0
    @701 commit w a=3001 d=77 dma epoch=0
    @650-695 xfer mem_write   a=2002 d=5a T71-76 waits=3
    |}]

(* RESET while the write to 2002 waits in TW *)
let abandon (t : Sim.t) =
  until t (fun t -> starts t 0x2002);
  set t.bench.ready 0;
  ticks t 4;
  reset t 3;
  set t.bench.ready 1

let%expect_test "reset_pending" =
  let t = Sim.create ~rom:program ~ram:pattern () in
  abandon t;
  Printf.printf "after the reset: [2002] %02x, loaded %02x\n" (Sim.ram_byte t 0x2002)
    (byte pattern 0x2002);
  let t, capture =
    observed (fun t ->
        abandon t;
        until t (committed ~write:true 0x2002);
        clocks t 20)
  in
  both "the program again" t capture;
  print_events capture [ 0x2002 ];
  [%expect
    {|
    after the reset: [2002] 23, loaded 23
    the program again: [2002] 5a, replayed 5a
    @0 bus-reset epoch=0
    @615 discarded w a=2002 since @597 epoch=0: reset
    @615 bus-reset epoch=1
    @587-614 abandoned mem_write   a=2002 d=5a T64-67 waits=2: reset
    @1220 commit w a=2002 d=5a cpu epoch=1
    @1202-1220 xfer mem_write   a=2002 d=5a T132-134 waits=0
    |}]

let%expect_test "top_binding" =
  let _, capture = observed (fun t -> ticks t 60) in
  Printf.printf "%d master cycles, %d T-states\n" capture.stats.cycles capture.stats.tstates;
  (* a CPU commit and the sample of its T-state are one master clock *)
  List.iter
    (function
      | Commits.Commit c ->
          let sample = List.assoc_opt c.cycle capture.frames in
          Printf.printf "commit @%s %04x: %s\n" (Rk86_clock.to_string c.cycle) (Option.get c.addr)
            (match sample with
            | Some f -> Printf.sprintf "T-state %s sampled on it" (Rk86_clock.to_string f.n)
            | None -> "no T-state sample")
      | _ -> ())
    (bus_outs capture);
  [%expect
    {|
    543 master cycles, 60 T-states
    commit @29 0000: T-state 2 sampled on it
    commit @65 0001: T-state 6 sampled on it
    commit @92 0002: T-state 9 sampled on it
    commit @119 f803: T-state 12 sampled on it
    commit @155 f804: T-state 16 sampled on it
    commit @182 f805: T-state 19 sampled on it
    commit @209 f806: T-state 22 sampled on it
    commit @245 f807: T-state 26 sampled on it
    commit @272 f808: T-state 29 sampled on it
    commit @299 2000: T-state 32 sampled on it
    commit @326 f809: T-state 35 sampled on it
    commit @362 f80a: T-state 39 sampled on it
    commit @389 f80b: T-state 42 sampled on it
    commit @425 2001: T-state 46 sampled on it
    commit @443 f80c: T-state 48 sampled on it
    commit @479 f80d: T-state 52 sampled on it
    commit @506 f80e: T-state 55 sampled on it
    commit @542 f80f: T-state 59 sampled on it
    |}]

(* The pins of the machine beside the bus. The program sets PPI 1 as the monitor does, sets the tape
   output, enables interrupts, which drives the speaker, and stores port C; then it undoes both and
   stores port C again:
     0000 jmp f803    f803 mvi a,8a  f805 sta 8003  f808 mvi a,01  f80a sta 8003
     f80d ei          f80e lda 8002  f811 sta 2000  f814 di        f815 mvi a,00
     f817 sta 8003    f81a lda 8002  f81d sta 2001  f820 jmp f820 *)
let tape =
  rom
    "\xc3\x03\xf8\x3e\x8a\x32\x03\x80\x3e\x01\x32\x03\x80\xfb\x3a\x02\x80\x32\x00\x20\xf3\x3e\x00\x32\x03\x80\x3a\x02\x80\x32\x01\x20\xc3\x20\xf8"

let%expect_test "speaker_and_tape" =
  let t = Sim.create ~rom:tape () in
  set t.i.tape_in 0;
  let was = ref (0, 0) in
  ticks t 150 ~each:(fun t ->
      let now = (get t.o.speaker, get t.o.tape_out) in
      if now <> !was then Printf.printf "speaker %d, tape out %d\n" (fst now) (snd now);
      was := now;
      if committed ~write:true 0x2000 t then set t.i.tape_in 1);
  Printf.printf "port C read with the tape input low %02x, high %02x\n" (Sim.ram_byte t 0x2000)
    (Sim.ram_byte t 0x2001);
  [%expect
    {|
    speaker 0, tape out 1
    speaker 0, tape out 0
    speaker 0, tape out 1
    speaker 1, tape out 1
    speaker 0, tape out 1
    speaker 0, tape out 0
    port C read with the tape input low e1, high f0
    |}]

let%expect_test "synthesis_build" =
  let ports c = List.concat_map Hardcaml.Signal.names c in
  let c = Rk86.Top.circuit ~simulation:false () in
  Printf.printf "inputs: %s\n" (String.concat " " (ports (Hardcaml.Circuit.inputs c)));
  Printf.printf "outputs beside the probes: %s\n"
    (ports (Hardcaml.Circuit.outputs c)
    |> List.filter (fun n ->
        List.exists
          (fun p -> String.starts_with ~prefix:p n)
          [ "speaker"; "tape"; "video_"; "unsupported" ])
    |> String.concat " ");
  [%expect
    {|
    inputs: tape_in modifiers keys rst_in clock
    outputs beside the probes: speaker tape_out video_dot video_dot_ce video_hlgt video_hrtc video_vrtc video_active unsupported
    |}]
