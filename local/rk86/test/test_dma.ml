(* The DMA controller alone, against a synthetic DRQ source and a CPU that grants HOLD, then on the
   machine, where the bench raises the request of channel 2. *)
open Hardcaml
open Rig
module Dma = Rk86.Dma
module Chip_sim = Cyclesim.With_interface (Dma.I) (Dma.O)

(* what the controller shows in one T-state of [period] master clocks, its tick in the last *)
type pins = {
  hrq : int;
  aen : int;
  addr : int;
  dack : int;
  commands : string list;
  tc : int;
  xfers : int;  (** master clocks with the strobe *)
  flagged : bool;
}

let period = 3

type chip = {
  sim : (Bits.t ref Dma.I.t, Bits.t ref Dma.O.t) Cyclesim.t;
  i : Bits.t ref Dma.I.t;
  o : Bits.t ref Dma.O.t;
}

let chip () =
  let sim = Chip_sim.create Dma.create in
  let i = Cyclesim.inputs sim in
  set i.ready 1;
  { sim; i; o = Cyclesim.outputs ~clock_edge:Before sim }

(* a register write that commits on one master clock; whether it was flagged *)
let write c a byte =
  set c.i.a a;
  set c.i.wdata byte;
  set c.i.write 1;
  Cyclesim.cycle c.sim;
  set c.i.write 0;
  get c.o.unsupported = 1

(* the two bytes of channel [n]'s address and terminal count *)
let channel c n ~address ~terminal =
  List.iter
    (fun (a, v) -> ignore (write c a (v land 0xff) || write c a (v lsr 8)))
    [ (2 * n, address); ((2 * n) + 1, terminal) ]

let mode c v = ignore (write c 8 v)

let commands (o : Bits.t ref Dma.O.t) =
  List.filter_map
    (fun (name, r) -> if get r = 1 then Some name else None)
    [ ("memr", o.memr); ("memw", o.memw); ("ior", o.ior); ("iow", o.iow) ]

(* one T-state. HLDA follows the HRQ it shows, as a CPU that is idle grants it, unless [grant] says
   otherwise. *)
let tstate ?(grant = true) c =
  let xfers = ref 0 and flagged = ref false in
  for k = 1 to period do
    set c.i.tick (Bool.to_int (k = period));
    Cyclesim.cycle c.sim;
    if get c.o.xfer = 1 then incr xfers;
    if get c.o.unsupported = 1 then flagged := true
  done;
  let p =
    {
      hrq = get c.o.hrq;
      aen = get c.o.aen;
      addr = get c.o.addr;
      dack = get c.o.dack;
      commands = commands c.o;
      tc = get c.o.tc;
      xfers = !xfers;
      flagged = !flagged;
    }
  in
  set c.i.hlda (if grant then p.hrq else 0);
  p

let describe p =
  Printf.sprintf "hrq=%d aen=%d a=%04x dack=%x tc=%d xfer=%d %s" p.hrq p.aen p.addr p.dack p.tc
    p.xfers (String.concat " " p.commands)

(* runs until [n] transfers; each returns its pins on the strobe *)
let transfers ?(each = ignore) c n =
  let rec go budget left acc =
    if left = 0 then List.rev acc
    else if budget = 0 then failwith "transfers: budget"
    else
      let p = tstate c in
      each p;
      if p.xfers = 0 then go (budget - 1) left acc else go (budget - 1) (left - 1) (p :: acc)
  in
  go (8 * (n + 4)) n []

let%expect_test "rom_sequence" =
  let c = chip () in
  (* as entry_video programs it (monitor.asm): stopped with auto load, channel 2, run *)
  mode c 0x80;
  List.iter (fun (a, v) -> ignore (write c a v)) [ (4, 0xd0); (4, 0x76); (5, 0x23); (5, 0x49) ];
  mode c 0xa4;
  set c.i.drq 0b0100;
  let tstates = ref 0 and hrq_low = ref 0 and flagged = ref false and tcs = ref [] in
  let each p =
    if !tstates > 0 && p.hrq = 0 then incr hrq_low;
    if p.flagged then flagged := true;
    incr tstates
  in
  let all = transfers ~each c ((2 * 2340) + 1) in
  let sequence = List.for_all Fun.id (List.mapi (fun k p -> p.addr = 0x76d0 + (k mod 2340)) all) in
  List.iteri (fun k p -> if p.tc = 1 then tcs := (k + 1, p.addr) :: !tcs) all;
  Printf.printf "%d transfers from 76d0 in order, restarting after 2340: %b\n" (List.length all)
    sequence;
  List.iter (fun (k, a) -> Printf.printf "TC on transfer %d, at %04x\n" k a) (List.rev !tcs);
  let restart = List.nth all 2340 and last = List.nth all 2339 in
  Printf.printf "%04x then %04x\n" last.addr restart.addr;
  Printf.printf "all on channel 2 with memw and ior: %b\n"
    (List.for_all (fun p -> p.dack = 4 && p.commands = [ "memw"; "ior" ] && p.xfers = 1) all);
  Printf.printf "%d T-states, HRQ low in %d after the first, flagged %b\n" !tstates !hrq_low
    !flagged;
  [%expect
    {|
    4681 transfers from 76d0 in order, restarting after 2340: true
    TC on transfer 2340, at 7ff3
    TC on transfer 4680, at 7ff3
    7ff3 then 76d0
    all on channel 2 with memw and ior: true
    18727 T-states, HRQ low in 0 after the first, flagged false
    |}]

(* with auto load, channel 3's registers are taken by the channel 2 cycle after TC, so they can still
   be rewritten between the two *)
let%expect_test "autoload_update" =
  let c = chip () in
  mode c 0x80;
  channel c 2 ~address:0x1000 ~terminal:0x4002;
  mode c 0x84;
  let run n =
    set c.i.drq 0b0100;
    let left = ref n and ack = ref 0 in
    let each p =
      if p.dack <> 0 && !ack = 0 then begin
        decr left;
        if !left = 0 then set c.i.drq 0
      end;
      ack := p.dack
    in
    let l = transfers ~each c n in
    ignore (tstate c);
    print_endline
      (String.concat " "
         (List.map (fun p -> Printf.sprintf "%04x%s" p.addr (if p.tc = 1 then " TC" else "")) l))
  in
  run 3;
  channel c 3 ~address:0x2000 ~terminal:0x4001;
  run 5;
  [%expect {|
    1000 1001 1002 TC
    2000 2001 TC 2000 2001 TC 2000
    |}]

(* DRQ held for three back to back transfers, READY low for two T-states from S3 of the second and
   for one in the third. The peripheral takes a byte on the strobe while acknowledged. *)
let%expect_test "one_byte_per_transfer" =
  List.iter
    (fun (what, byte) ->
      Printf.printf "%s\n" what;
      let c = chip () in
      channel c 2 ~address:0x3000 ~terminal:0x4002;
      mode c byte;
      set c.i.drq 0b0100;
      let cycle = ref 0 and acked = ref 0 in
      let bytes = ref [] and strobes = ref 0 and levels = ref 0 in
      for _ = 1 to 20 do
        let p = tstate c in
        print_endline (describe p);
        if p.dack = 4 then begin
          if !acked = 0 then begin
            incr cycle;
            incr levels
          end;
          incr acked
        end
        else acked := 0;
        strobes := !strobes + p.xfers;
        if p.xfers > 0 && p.dack = 4 then bytes := p.addr :: !bytes;
        if !cycle = 3 then set c.i.drq 0;
        let waits = (!cycle = 2 && (!acked = 1 || !acked = 2)) || (!cycle = 3 && !acked = 1) in
        set c.i.ready (Bool.to_int (not waits))
      done;
      Printf.printf "DACK levels %d, strobes of one master clock %d, bytes taken: %s\n\n" !levels
        !strobes
        (String.concat " " (List.rev_map (Printf.sprintf "%04x") !bytes)))
    [ ("normal write", 0x04); ("extended write", 0x24) ];
  [%expect
    {|
    normal write
    hrq=0 aen=0 a=0000 dack=0 tc=0 xfer=0
    hrq=1 aen=0 a=0000 dack=0 tc=0 xfer=0
    hrq=1 aen=0 a=0000 dack=0 tc=0 xfer=0
    hrq=1 aen=1 a=3000 dack=0 tc=0 xfer=0
    hrq=1 aen=1 a=3000 dack=4 tc=0 xfer=0 ior
    hrq=1 aen=1 a=3000 dack=4 tc=0 xfer=0 memw ior
    hrq=1 aen=1 a=3000 dack=4 tc=0 xfer=1 memw ior
    hrq=1 aen=1 a=3001 dack=0 tc=0 xfer=0
    hrq=1 aen=1 a=3001 dack=4 tc=0 xfer=0 ior
    hrq=1 aen=1 a=3001 dack=4 tc=0 xfer=0 memw ior
    hrq=1 aen=1 a=3001 dack=4 tc=0 xfer=0 memw ior
    hrq=1 aen=1 a=3001 dack=4 tc=0 xfer=0 memw ior
    hrq=1 aen=1 a=3001 dack=4 tc=0 xfer=1 memw ior
    hrq=1 aen=1 a=3002 dack=0 tc=0 xfer=0
    hrq=1 aen=1 a=3002 dack=4 tc=0 xfer=0 ior
    hrq=1 aen=1 a=3002 dack=4 tc=1 xfer=0 memw ior
    hrq=1 aen=1 a=3002 dack=4 tc=1 xfer=0 memw ior
    hrq=1 aen=1 a=3002 dack=4 tc=1 xfer=1 memw ior
    hrq=0 aen=0 a=3003 dack=0 tc=0 xfer=0
    hrq=0 aen=0 a=3003 dack=0 tc=0 xfer=0
    DACK levels 3, strobes of one master clock 3, bytes taken: 3000 3001 3002

    extended write
    hrq=0 aen=0 a=0000 dack=0 tc=0 xfer=0
    hrq=1 aen=0 a=0000 dack=0 tc=0 xfer=0
    hrq=1 aen=0 a=0000 dack=0 tc=0 xfer=0
    hrq=1 aen=1 a=3000 dack=0 tc=0 xfer=0
    hrq=1 aen=1 a=3000 dack=4 tc=0 xfer=0 memw ior
    hrq=1 aen=1 a=3000 dack=4 tc=0 xfer=0 memw ior
    hrq=1 aen=1 a=3000 dack=4 tc=0 xfer=1 memw ior
    hrq=1 aen=1 a=3001 dack=0 tc=0 xfer=0
    hrq=1 aen=1 a=3001 dack=4 tc=0 xfer=0 memw ior
    hrq=1 aen=1 a=3001 dack=4 tc=0 xfer=0 memw ior
    hrq=1 aen=1 a=3001 dack=4 tc=0 xfer=0 memw ior
    hrq=1 aen=1 a=3001 dack=4 tc=0 xfer=0 memw ior
    hrq=1 aen=1 a=3001 dack=4 tc=0 xfer=1 memw ior
    hrq=1 aen=1 a=3002 dack=0 tc=0 xfer=0
    hrq=1 aen=1 a=3002 dack=4 tc=0 xfer=0 memw ior
    hrq=1 aen=1 a=3002 dack=4 tc=1 xfer=0 memw ior
    hrq=1 aen=1 a=3002 dack=4 tc=1 xfer=0 memw ior
    hrq=1 aen=1 a=3002 dack=4 tc=1 xfer=1 memw ior
    hrq=0 aen=0 a=3003 dack=0 tc=0 xfer=0
    hrq=0 aen=0 a=3003 dack=0 tc=0 xfer=0
    DACK levels 3, strobes of one master clock 3, bytes taken: 3000 3001 3002
    |}]

let%expect_test "priority_tc_stop_and_override" =
  let c = chip () in
  (* the flip-flop is cleared by a mode write: the stray byte before it is overwritten *)
  ignore (write c 0 0xee);
  mode c 0x00;
  channel c 0 ~address:0x0100 ~terminal:0x4001;
  channel c 2 ~address:0x0200 ~terminal:0x8002;
  mode c 0x45;
  set c.i.drq 0b0101;
  List.iter
    (fun p ->
      Printf.printf "channel mask %x a=%04x tc=%d %s\n" p.dack p.addr p.tc
        (String.concat " " p.commands))
    (transfers c 5);
  let after = List.init 8 (fun _ -> tstate c) in
  Printf.printf "both stopped at TC: HRQ %b\n" (List.exists (fun p -> p.hrq = 1) after);
  (* HLDA taken away in S2: the cycle completes, then HRQ falls and rises again *)
  mode c 0x00;
  channel c 0 ~address:0x0400 ~terminal:0x4009;
  mode c 0x01;
  set c.i.drq 0b0001;
  let rec until_dack () =
    let p = tstate c in
    if p.dack = 0 then until_dack () else p
  in
  print_endline (describe (until_dack ()));
  set c.i.hlda 0;
  for k = 1 to 6 do
    print_endline (describe (tstate ~grant:(k > 3) c))
  done;
  [%expect
    {|
    channel mask 1 a=0100 tc=0 memw ior
    channel mask 1 a=0101 tc=1 memw ior
    channel mask 4 a=0200 tc=0 memr iow
    channel mask 4 a=0201 tc=0 memr iow
    channel mask 4 a=0202 tc=1 memr iow
    both stopped at TC: HRQ false
    hrq=1 aen=1 a=0400 dack=1 tc=0 xfer=0 ior
    hrq=1 aen=1 a=0400 dack=1 tc=0 xfer=0 memw ior
    hrq=1 aen=1 a=0400 dack=1 tc=0 xfer=1 memw ior
    hrq=0 aen=0 a=0401 dack=0 tc=0 xfer=0
    hrq=1 aen=0 a=0401 dack=0 tc=0 xfer=0
    hrq=1 aen=0 a=0401 dack=0 tc=0 xfer=0
    hrq=1 aen=1 a=0401 dack=0 tc=0 xfer=0
    |}]

let%expect_test "verify_and_flags" =
  let c = chip () in
  channel c 1 ~address:0x0500 ~terminal:0x0000;
  mode c 0x42;
  set c.i.drq 0b0010;
  set c.i.ready 0;
  for _ = 1 to 8 do
    print_endline (describe (tstate c))
  done;
  let flagged what v = Printf.printf "%s: %b\n" what v in
  flagged "rotating priority" (write c 8 0x10);
  flagged "register 9" (write c 9 0x00);
  flagged "count, low byte c0" (write c 1 0xc0);
  flagged "count, high byte c0" (write c 1 0xc0);
  flagged "mode a4" (write c 8 0xa4);
  [%expect
    {|
    hrq=0 aen=0 a=0000 dack=0 tc=0 xfer=0
    hrq=1 aen=0 a=0000 dack=0 tc=0 xfer=0
    hrq=1 aen=0 a=0000 dack=0 tc=0 xfer=0
    hrq=1 aen=1 a=0500 dack=0 tc=0 xfer=0
    hrq=1 aen=1 a=0500 dack=2 tc=0 xfer=0
    hrq=1 aen=1 a=0500 dack=2 tc=1 xfer=0
    hrq=1 aen=1 a=0500 dack=2 tc=1 xfer=0
    hrq=0 aen=0 a=0501 dack=0 tc=0 xfer=0
    rotating priority: true
    register 9: true
    count, low byte c0: false
    count, high byte c0: true
    mode a4: false
    |}]

(* On the machine. The program sets channel 2 to [terminal] from 3000 and the mode set register to
   enable it, then loops:
     f81f lda 2000    f822 sta 2001    f825 jmp f81f *)
let program ~terminal =
  let store port v = Printf.sprintf "\x3e%c\x32%c\xe0" (Char.chr v) (Char.chr port) in
  rom
    (String.concat ""
       [
         "\xc3\x03\xf8\x31\x00\x70";
         store 0x04 0x00;
         store 0x04 0x30;
         store 0x05 (terminal land 0xff);
         store 0x05 (terminal lsr 8);
         store 0x08 0x04;
         "\x3a\x00\x20\x32\x01\x20\xc3\x1f\xf8";
       ])

let looping ~terminal =
  let t = Sim.create ~rom:(program ~terminal) ~ram:pattern () in
  until t (committed ~write:false 0x2000);
  t

(* raises the request and drops it with the DACK of the [n]th transfer, as the cycles after it go *)
let request (t : Sim.t) n =
  set t.bench.drq 1;
  let left = ref n and ack = ref false in
  fun (t : Sim.t) ->
    let now = get t.o.obs_dack <> 0 in
    if now && not !ack then begin
      decr left;
      if !left = 0 then set t.bench.drq 0
    end;
    ack := now

let line (t : Sim.t) =
  let p = t.o.pins in
  Printf.sprintf "%-4s hrq=%d hlda=%d dack=%x %s"
    (if get p.sync = 1 then "sync"
     else if get p.dbin = 1 then "dbin"
     else if get p.wr_n = 0 then "wr"
     else "")
    (get t.o.obs_hrq) (get p.hlda) (get t.o.obs_dack)
    (match commit t with
    | Some c ->
        Printf.sprintf "%s %04x %02x %s"
          (if c.write then "w" else "r")
          c.addr c.data
          (if c.dma then "dma" else "cpu")
    | None -> "")

let%expect_test "back_to_back_handoff" =
  let t = looping ~terminal:0x40ff in
  let early = ref 0 in
  List.iter
    (fun (what, addr) ->
      Printf.printf "request in T1 of the %s\n" what;
      until t (fun t -> starts t addr);
      let drop = request t 1 in
      let left = ref 11 in
      until t (fun t ->
          drop t;
          (* the second master drives the bus under a strobe of the CPU's *)
          let strobe = get t.o.pins.dbin = 1 || get t.o.pins.wr_n = 0 in
          if strobe && get t.o.commit.bus_owner = 1 then incr early;
          if ticked t then begin
            print_endline (line t);
            decr left
          end;
          !left = 0))
    [ ("read of 2000", 0x2000); ("write of 2001", 0x2001) ];
  Printf.printf "master clocks with the DMA on the bus under a CPU strobe: %d\n" !early;
  [%expect
    {|
    request in T1 of the read of 2000
    sync hrq=0 hlda=0 dack=0
    dbin hrq=1 hlda=0 dack=0 r 2000 21 cpu
         hrq=1 hlda=1 dack=0
         hrq=1 hlda=1 dack=0
         hrq=1 hlda=1 dack=4
         hrq=1 hlda=1 dack=4
         hrq=1 hlda=1 dack=4 r 3000 31 dma
         hrq=0 hlda=1 dack=0
    sync hrq=0 hlda=0 dack=0
    dbin hrq=0 hlda=0 dack=0 r f822 32 cpu
         hrq=0 hlda=0 dack=0
    request in T1 of the write of 2001
    sync hrq=0 hlda=0 dack=0
         hrq=1 hlda=0 dack=0
    wr   hrq=1 hlda=0 dack=0 w 2001 21 cpu
         hrq=1 hlda=1 dack=0
         hrq=1 hlda=1 dack=0
         hrq=1 hlda=1 dack=4
         hrq=1 hlda=1 dack=4
         hrq=1 hlda=1 dack=4 r 3001 32 dma
         hrq=0 hlda=1 dack=0
    sync hrq=0 hlda=0 dack=0
    dbin hrq=0 hlda=0 dack=0 r f825 c3 cpu
    master clocks with the DMA on the bus under a CPU strobe: 0
    |}]

let%expect_test "burst_of_8" =
  let t = looping ~terminal:0x40ff in
  let burst () =
    let drop = request t 8 in
    let tstate = ref 0 and made = ref [] and cpu = ref 0 in
    let hrq = ref 0 and hlda = ref 0 and was = ref (0, 0) in
    let each (t : Sim.t) =
      drop t;
      let h = get t.o.obs_hrq and a = get t.o.pins.hlda in
      if h > fst !was then incr hrq;
      if a > snd !was then incr hlda;
      was := (h, a);
      (match commit t with
      | Some c when c.dma -> made := (!tstate, c) :: !made
      | Some _ when !made <> [] && List.length !made < 8 -> incr cpu
      | _ -> ());
      if ticked t then incr tstate
    in
    clocks ~each t 600;
    let made = List.rev !made in
    let first = fst (List.hd made) in
    print_endline
      (String.concat " "
         (List.map
            (fun (k, c) ->
              Printf.sprintf "%s%04x=%02x@%d" (if c.write then "w" else "") c.addr c.data (k - first))
            made));
    Printf.printf "HRQ rose %d time(s), HLDA %d; CPU commits within the burst: %d\n" !hrq !hlda !cpu;
    Printf.printf "after it: HRQ %d, HLDA %d\n" (get t.o.obs_hrq) (get t.o.pins.hlda);
    until t (committed ~write:true 0x2001)
  in
  burst ();
  burst ();
  [%expect
    {|
    3000=31@0 3001=32@4 3002=33@8 3003=34@12 3004=35@16 3005=36@20 3006=37@24 3007=38@28
    HRQ rose 1 time(s), HLDA 1; CPU commits within the burst: 0
    after it: HRQ 0, HLDA 0
    3008=39@0 3009=3a@4 300a=3b@8 300b=3c@12 300c=3d@16 300d=3e@20 300e=3f@24 300f=40@28
    HRQ rose 1 time(s), HLDA 1; CPU commits within the burst: 0
    after it: HRQ 0, HLDA 0
    |}]

(* MEMR and MEMW are swapped: the controller's write cycle reads the RK86's memory, its read cycle
   writes it, with the peripheral's byte *)
let%expect_test "reversed_direction" =
  List.iter
    (fun (what, terminal) ->
      let c = chip () in
      channel c 2 ~address:0x3000 ~terminal;
      mode c 0x04;
      set c.i.drq 0b0100;
      let p = List.hd (transfers c 1) in
      let m = Dma.master c.o ~data:c.i.wdata in
      Printf.printf "%s: %s; the bus reads %d, writes %d\n" what (String.concat " " p.commands)
        (get m.dma_read) (get m.dma_write))
    [ ("write cycle", 0x4000); ("read cycle", 0x8000) ];
  [%expect
    {|
    write cycle: memw ior; the bus reads 1, writes 0
    read cycle: memr iow; the bus reads 0, writes 1
    |}];
  List.iter
    (fun terminal ->
      let t = looping ~terminal in
      let drop = request t 4 and made = ref [] in
      clocks t 400 ~each:(fun t ->
          drop t;
          match commit t with Some c when c.dma -> made := c :: !made | _ -> ());
      List.iter
        (fun c ->
          Printf.printf "%s %04x %02x, loaded %02x, RAM %02x\n"
            (if c.write then "w" else "r")
            c.addr c.data (byte pattern c.addr) (Sim.ram_byte t c.addr))
        (List.rev !made))
    [ 0x4003; 0x8003 ];
  [%expect
    {|
    r 3000 31, loaded 31, RAM 31
    r 3001 32, loaded 32, RAM 32
    r 3002 33, loaded 33, RAM 33
    r 3003 34, loaded 34, RAM 34
    w 3000 ff, loaded 31, RAM ff
    w 3001 ff, loaded 32, RAM ff
    w 3002 ff, loaded 33, RAM ff
    w 3003 ff, loaded 34, RAM ff
    |}]
