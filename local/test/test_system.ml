(* R7: the core behind its 8228-style system controller. Memory and ports driven by the strobes give
   the runs that the status word gives, and each kind of cycle raises its own strobe. *)
open I8080_rtl

let parse text = match Stimulus.parse text with Ok s -> s | Error e -> failwith e

let run ~strobes ?(halt_stop = true) ?(max_tstates = 200) ?probe ~stim program =
  let memory = Harness.new_memory () in
  Harness.load_program memory ~origin:0 program;
  Harness.run ~strobes ~halt_stop ~max_tstates ?probe
    ~stim:(parse ("reset 0 @4\n" ^ stim))
    ~memory ()

(* LXI SP,2000; IN 10; OUT 20; STA 3000; LDA 3000; PUSH B; POP B; EI; NOP; HLT. The halt cycle is
   cycle 26; an interrupt ends it with RST 7. *)
let kinds = "\x31\x00\x20\xdb\x10\xd3\x20\x32\x00\x30\x3a\x00\x30\xc5\xc1\xfb\x00\x76"
let kinds_stim = "io 10 5a\ninta ff\nint 1 @m26+3\nint 0 @m27+1\n"

let%expect_test "the strobes drive the same runs as the status word" =
  let nops = "\xfb" ^ String.make 0x40 '\x00' in
  let cases =
    [
      ("fixture", Fixture.program, "", true, 100);
      ("waits", Fixture.program, "ready 0 @m1+1\nready 1 @m1+4\n", true, 100);
      ("hold", Fixture.program, "hold 1 @6\nhold 0 @12\nhold 1 @23\nhold 0 @29\n", true, 100);
      ("int", nops, "inta cd 20 00\nint 1 @m1+1\nint 0 @m2+1\n", true, 60);
      ("halt-int", kinds, kinds_stim, false, 160);
      ("in-out", "\xdb\x10\xd3\x20\xdb\x10\xd3\x21\x76", "io 10 41 42\n", true, 100);
    ]
  in
  List.iter
    (fun (name, program, stim, halt_stop, max_tstates) ->
      let r strobes = run ~strobes ~halt_stop ~max_tstates ~stim program in
      let a = r false and b = r true in
      let same =
        Harness.pin_trace a = Harness.pin_trace b
        && a.writes = b.writes && a.io_out = b.io_out && a.counted = b.counted
        && Bytes.equal a.memory b.memory
      in
      Printf.printf "%s: %s, %d writes, %d OUTs\n" name
        (if same then "same" else "DIFFERENT")
        (List.length b.writes) (List.length b.io_out))
    cases;
  [%expect
    {|
    fixture: same, 1 writes, 0 OUTs
    waits: same, 1 writes, 0 OUTs
    hold: same, 1 writes, 0 OUTs
    int: same, 2 writes, 0 OUTs
    halt-int: same, 5 writes, 1 OUTs
    in-out: same, 0 writes, 2 OUTs
    |}]

let%expect_test "each kind of cycle raises its strobe" =
  (* per machine cycle: the status word, the strobes seen during it, and M1, STACK, HLTA as latched *)
  let cycles = ref [] in
  let probe _ (o : Hardcaml.Bits.t ref System.O.t) =
    let bit r = Hardcaml.Bits.to_int !r = 1 in
    let s = o.sys in
    if bit o.core.pins.sync then
      cycles := (Hardcaml.Bits.to_int !(o.core.pins.dout), ref [], ref "") :: !cycles
    else
      match !cycles with
      | (_, seen, latched) :: _ ->
          List.iter
            (fun (n, r) -> if not (bit r || List.mem n !seen) then seen := !seen @ [ n ])
            [
              ("MEMR", s.memr_n);
              ("MEMW", s.memw_n);
              ("IOR", s.ior_n);
              ("IOW", s.iow_n);
              ("INTA", s.inta_n);
            ];
          latched :=
            String.concat ""
              [
                (if bit s.m1 then " M1" else "");
                (if bit s.stack_cyc then " STACK" else "");
                (if bit s.halt_ack then " HLTA" else "");
              ]
      | [] -> ()
  in
  let _ = run ~strobes:true ~halt_stop:false ~max_tstates:130 ~probe ~stim:kinds_stim kinds in
  let shown = Hashtbl.create 16 in
  List.iter
    (fun (status, seen, latched) ->
      if not (Hashtbl.mem shown status) then begin
        Hashtbl.add shown status ();
        Printf.printf "%02x: %s;%s\n" status (String.concat " " !seen) !latched
      end)
    (List.rev !cycles);
  [%expect
    {|
    a2: MEMR; M1
    82: MEMR;
    42: IOR;
    10: IOW;
    00: MEMW;
    04: MEMW; STACK
    86: MEMR; STACK
    8a: ; HLTA
    2b: INTA; M1 HLTA
    |}]

let%expect_test "history_off_callbacks" =
  let go history =
    let memory = Harness.new_memory () in
    Harness.load_program memory ~origin:0 kinds;
    let writes = ref [] and outs = ref [] in
    let r =
      Harness.run ~history ~record:false ~halt_stop:false ~max_tstates:160
        ~on_write:(fun w -> writes := w :: !writes)
        ~on_out:(fun o -> outs := o :: !outs)
        ~stim:(parse ("reset 0 @4\n" ^ kinds_stim))
        ~memory ()
    in
    (r, List.rev !writes, List.rev !outs)
  in
  let on, writes, outs = go true and off, writes', outs' = go false in
  Printf.printf "%d writes, %d OUTs; callbacks equal the history: %b; the same without it: %b\n"
    (List.length writes) (List.length outs)
    (writes = on.writes && outs = on.io_out)
    (writes' = writes && outs' = outs);
  Printf.printf "listed without history: %d writes, %d OUTs\n" (List.length off.writes)
    (List.length off.io_out);
  [%expect
    {|
    5 writes, 1 OUTs; callbacks equal the history: true; the same without it: true
    listed without history: 0 writes, 0 OUTs
    |}]

(* MVI A,5a; STA 3000; HLT (or OUT 20), cut or reset around the T3 sample of the write. Stimulus
   samples are absolute: RESET clears the cycle anchors. *)
let sta = "\x3e\x5a\x32\x00\x30\x76"
let out20 = "\x3e\x5a\xd3\x20\x76"
let at signal n = Printf.sprintf "%s @%d\n" signal n

(* [length]: samples recorded from T3 on, T3 itself the first *)
let cut ?(program = sta) ~length stim =
  let t3 =
    let r = run ~strobes:false ~stim:"" program in
    (List.find (fun (s : Harness.sample) -> not (s.wr_n || s.wait)) r.samples).n
  in
  let r = run ~strobes:false ~max_tstates:(t3 + length) ~stim:(stim t3) program in
  Printf.printf "[3000]=%02x, %d writes, %d OUTs"
    (Char.code (Bytes.get r.memory 0x3000))
    (List.length r.writes) (List.length r.io_out);
  Option.iter
    (fun (w : Harness.write) -> Printf.printf ", pending write %02x@%04x" w.data w.addr)
    r.pending_write;
  Option.iter (fun (p, b) -> Printf.printf ", pending OUT %02x to %02x" b p) r.pending_out;
  print_newline ()

let none _ = ""

(* READY low in T2 keeps the write in Tw *)
let wait_from_t2 t3 = at "ready 0" (t3 - 1)

let%expect_test "write_cut_before_t3" =
  cut ~length:0 none;
  [%expect {| [3000]=00, 0 writes, 0 OUTs |}]

let%expect_test "write_cut_after_t3" =
  cut ~length:1 none;
  [%expect {| [3000]=5a, 1 writes, 0 OUTs |}]

let%expect_test "write_cut_in_tw" =
  cut ~length:2 wait_from_t2;
  cut ~program:out20 ~length:2 wait_from_t2;
  [%expect
    {|
    [3000]=00, 0 writes, 0 OUTs, pending write 5a@3000
    [3000]=00, 0 writes, 0 OUTs, pending OUT 5a to 20
    |}]

let%expect_test "write_reset_in_tw" =
  cut ~length:6 (fun t3 -> wait_from_t2 t3 ^ at "reset 1" (t3 + 1));
  [%expect {| [3000]=00, 0 writes, 0 OUTs |}]

let%expect_test "write_reset_on_completion" =
  cut ~length:6 (at "reset 1");
  [%expect {| [3000]=00, 0 writes, 0 OUTs |}]

let%expect_test "write_reset_after_completion" =
  cut ~length:6 (fun t3 -> at "reset 1" (t3 + 1));
  [%expect {| [3000]=5a, 1 writes, 0 OUTs |}]

(* EI; HLT with INT, held to the end, and HOLD placed around [h], the first TWH sample. Shown: the
   T-states with HLDA, the T1 of each acknowledge cycle, and how many of their T-states had HLDA. *)
let halt_exit ?int_off ~int_at ~hold_at ~release () =
  let program = "\xfb\x76" in
  let trace stim = (run ~strobes:false ~halt_stop:false ~max_tstates:40 ~stim program).samples in
  let h = (List.find (fun (s : Harness.sample) -> s.tstate = Core.twh) (trace "")).n in
  let samples =
    trace
      (at "int 1" (h + int_at)
      ^ at "hold 1" (h + hold_at)
      ^ at "hold 0" (h + release)
      ^ Option.fold ~none:"" ~some:(fun k -> at "int 0" (h + k)) int_off)
  in
  let hlda = ref 0 and acks = ref [] and in_ack = ref false and granted = ref 0 in
  List.iter
    (fun (s : Harness.sample) ->
      if s.sync then begin
        in_ack := Option.get s.dout land 1 = 1;
        if !in_ack then acks := Printf.sprintf "h%+d" (s.n - h) :: !acks
      end;
      if s.hlda then incr hlda;
      if s.hlda && !in_ack then incr granted)
    samples;
  Printf.printf "INT h%+d, HOLD h%+d to h%+d: HLDA %d, INTA at [%s], %d with HLDA\n" int_at hold_at
    release !hlda
    (String.concat " " (List.rev !acks))
    !granted

let%expect_test "halt_hold_with_int" =
  (* the same enabled edge, in TWH and in the T2 of the halt cycle *)
  halt_exit ~int_at:1 ~hold_at:1 ~release:7 ();
  halt_exit ~int_at:(-1) ~hold_at:(-1) ~release:7 ();
  [%expect
    {|
    INT h+1, HOLD h+1 to h+7: HLDA 6, INTA at [h+10], 0 with HLDA
    INT h-1, HOLD h-1 to h+7: HLDA 8, INTA at [h+10], 0 with HLDA
    |}]

let%expect_test "halt_hold_in_countdown" =
  halt_exit ~int_at:1 ~hold_at:2 ~release:8 ();
  halt_exit ~int_at:1 ~hold_at:3 ~release:8 ();
  (* INT is sampled again: one that falls while HOLD is granted is not taken *)
  halt_exit ~int_at:1 ~hold_at:2 ~release:8 ~int_off:5 ();
  [%expect
    {|
    INT h+1, HOLD h+2 to h+8: HLDA 6, INTA at [h+11], 0 with HLDA
    INT h+1, HOLD h+3 to h+8: HLDA 5, INTA at [h+11], 0 with HLDA
    INT h+1, HOLD h+2 to h+8: HLDA 6, INTA at [], 0 with HLDA
    |}]
