(* The debugger's controller on the machine (design 5.5): its steps and its stops. Each scenario fails
   with a message and prints one line when it holds, so the same text serves every engine. *)
module Clock = Rk86_clock
module Decode = Rk86_engine.Decode
module Fixture = Rk86_engine_fixture.Fixture
module Stop = Rk86_engine.Stop
module Debug = Rk86_web_core.Debug
open Rk86_console_lib
open Stop_scenarios

module Make (E : Rk86_engine.Engine.S) = struct
  module H = Harness.Make (E)
  module L = H.L

  module D = Debug.Make (struct
    type t = L.t
    type batch = L.batch

    let also = L.also
    let set_breaks = L.set_breaks
    let round ?limit l = L.round ?limit l
    let hits (b : L.batch) = b.hits
    let clocks (b : L.batch) = b.clocks
  end)

  let cycle l = clock (L.cycle l)

  let run_to l c =
    while cycle l < c do
      ignore (L.round ~limit:(c - cycle l) l)
    done

  let until_stopped d l =
    let rec go n =
      if n > 5_000 then fail "no stop in %d rounds" n;
      match D.turn d l with `More -> go (n + 1) | `Stopped report -> report
    in
    go 0

  let step d l kind budget =
    Debug.start d (Debug.Step (kind, budget));
    until_stopped d l

  let target what = function Debug.Target hits -> hits | _ -> fail "%s: not at its target" what

  let full () =
    let h = H.create ~tier:Full () in
    (h, H.loop h, Debug.create ())

  (* an instruction step stops at an accepted fetch, whose registers are those before the instruction
     of the decode that ran without stops *)
  let instruction_steps () =
    let steps = 30 in
    let truth = Array.of_list (instructions (probe (module E) 300_000)) in
    check "instructions to compare" (Array.length truth > steps);
    let _, l, d = full () in
    let snaps =
      Array.init steps (fun k ->
          let hits = target "an instruction step" (step d l Debug.Instr None) in
          check "an accepted fetch" (Stop.mem hits Stop.Accepted_fetch);
          match Decode.snapshot (L.decoder l) with
          | Some s -> s
          | None -> fail "step %d: no snapshot" k)
    in
    let changed = ref 0 in
    Array.iteri
      (fun k (s : Decode.snapshot) ->
        let i = truth.(k) in
        if i.pc <> Some s.pc then fail "step %d: the address is not the instruction's" k;
        if i.before <> Some s.regs then fail "step %d: the registers differ from the decode" k;
        if k > 0 && snaps.(k - 1).regs <> s.regs then incr changed)
      snaps;
    check "the registers change along the way" (!changed >= 5);
    (* MVI A and INX H, where the boot has them *)
    let hl (r : I8080_core.Regs.t) =
      match (r.h, r.l) with Some h, Some l -> Some ((h lsl 8) lor l) | _ -> None
    in
    Array.iteri
      (fun k (i : I8080_core.Instr.t) ->
        if k < steps - 1 then
          match i.text with
          | Some t when String.starts_with ~prefix:"MVI A," t ->
              check "MVI A loads its operand" (snaps.(k + 1).regs.a = Some (List.nth i.bytes 1))
          | Some t when String.starts_with ~prefix:"INX H" t ->
              check "INX H adds one"
                (hl snaps.(k + 1).regs
                = Option.map (fun v -> (v + 1) land 0xffff) (hl snaps.(k).regs))
          | _ -> ())
      truth;
    print_endline "instruction steps: the registers are those of the decode"

  (* a T-state step, a budget that ends on the tick and one that ends a clock before it *)
  let tstate_steps () =
    let first = (List.hd (Fixture.fetches (probe (module E) 20_000))).accepted in
    let _, l, d = full () in
    run_to l (clock first + 20);
    let hits = target "a T-state" (step d l Debug.Tstate None) in
    check "a tick" (Stop.to_int hits = Stop.bit Stop.Tick);
    let c = cycle l in
    ignore (target "the ninth clock" (step d l Debug.Tstate (Some 9)));
    check "a tick on the last clock of the budget is a hit" (cycle l = c + 9);
    (match step d l Debug.Tstate (Some 8) with
    | Debug.Exhausted { budget = 8 } -> ()
    | _ -> fail "eight clocks do not reach the next tick");
    check "the budget is spent" (cycle l = c + 17);
    ignore (target "the next tick" (step d l Debug.Tstate (Some 1)));
    check "one clock more" (cycle l = c + 18);
    print_endline "T-state steps: a hit on the last clock of a budget is not an expiry"

  (* a run to a breakpoint, and not again on the same fetch *)
  let run_to_break () =
    let fetches = Fixture.fetches (probe (module E) 60_000) in
    let f = unique fetches in
    let _, l, d = full () in
    Debug.set_break d f.addr true;
    Debug.start d (Debug.Run None);
    (match until_stopped d l with
    | Debug.Interrupted { target = None; by } ->
        check "a break and no more" (Stop.to_int by = Stop.bit Stop.Break)
    | _ -> fail "the run did not stop at the breakpoint");
    check "one clock past the fetch" (cycle l = clock f.accepted + 1);
    (match Decode.snapshot (L.decoder l) with
    | Some s -> check "the snapshot is the fetch" (s.pc = f.addr && Clock.equal s.cycle f.accepted)
    | None -> fail "no snapshot at the breakpoint");
    check "the controller ends with the command" (not (Debug.active d));
    Debug.start d (Debug.Run (Some 1));
    (match until_stopped d l with
    | Debug.Exhausted { budget = 1 } -> ()
    | _ -> fail "the fetch fired twice");
    check "no clock more than the budget" (cycle l = clock f.accepted + 2);
    print_endline "run to a breakpoint: the fetch is taken once"

  (* a breakpoint strictly before the end of a field interrupts a frame step there; the next step reaches
     the field *)
  let frame_step () =
    let _, l, d = full () in
    let hits = target "a frame step" (step d l Debug.Frame None) in
    check "a field" (Stop.mem hits Stop.Frame);
    let frame = cycle l in
    let fetches =
      List.filter
        (fun (f : Fixture.fetch) -> clock f.accepted < frame)
        (Fixture.fetches (probe (module E) frame))
    in
    let f = unique fetches in
    let _, l, d = full () in
    Debug.set_break d f.addr true;
    (match step d l Debug.Frame None with
    | Debug.Interrupted { target = Some Frame; by } ->
        check "a break and no field" (Stop.to_int by = Stop.bit Stop.Break)
    | _ -> fail "the breakpoint did not interrupt the step");
    check "at the fetch" (cycle l = clock f.accepted + 1);
    ignore (target "the second step" (step d l Debug.Frame None));
    check "at the end of the field" (cycle l = frame);
    print_endline "frame step: a breakpoint interrupts it, the next one reaches the field"

  (* a round of bounded length with a request due on its last clock: it ends there, the request is
     delivered once, and the rounds that follow go on *)
  let paused () =
    let _, l, d = full () in
    Debug.start d (Debug.Run None);
    check "a round more" (D.turn d l = `More);
    Debug.start d Debug.Pause;
    check "a pause" (D.turn d l = `Stopped Debug.Paused);
    check "nothing to turn"
      (match D.turn d l with _ -> false | exception Invalid_argument _ -> true);
    print_endline "pause: ends the command at the next turn"

  (* a run has no budget: it goes on past a second of machine time, and a pause ends it *)
  let unbounded_run () =
    let h = H.create ~tier:Console () in
    let l = H.loop h and d = Debug.create () in
    Debug.start d (Debug.Run None);
    while cycle l <= 17_000_000 do
      match D.turn d l with `More -> () | `Stopped _ -> fail "the run stopped at %d" (cycle l)
    done;
    Debug.start d Debug.Pause;
    check "a pause" (D.turn d l = `Stopped Debug.Paused);
    print_endline "run: no budget, past a second of machine time"

  (* the program of the fixture, started from the monitor: LXI H, MVI M and INX H, one step each *)
  let program_steps () =
    let image = Fixture.program in
    let h = H.create ~tier:Full ~image () in
    let l = H.loop h and d = Debug.create () in
    H.script h ~at:0 (Inject.Start (Inject.launch_keys 0));
    Debug.set_break d 0 true;
    let run_to_zero what =
      Debug.start d (Debug.Run None);
      match until_stopped d l with
      | Debug.Interrupted { target = None; _ } -> ()
      | _ -> fail "%s: no stop at 0000" what
    in
    run_to_zero "the boot";
    run_to_zero "the program";
    Debug.set_break d 0 false;
    let at_step what pc =
      ignore (target what (step d l Debug.Instr None));
      match Decode.snapshot (L.decoder l) with
      | Some s when s.pc = pc -> s.regs
      | _ -> fail "%s: not at %04x" what pc
    in
    let hl (r : I8080_core.Regs.t) =
      match (r.h, r.l) with Some h, Some l -> Some ((h lsl 8) lor l) | _ -> None
    in
    let regs = at_step "after LXI H" 3 in
    check "LXI H loaded the address" (hl regs = Some Fixture.marker_addr);
    ignore (at_step "after MVI M" 5);
    (match L.ram l with
    | Some ram ->
        check "MVI M stored the first character"
          (ram Fixture.marker_addr = Char.code Fixture.marker.[0])
    | None -> ());
    let regs = at_step "after INX H" 6 in
    check "INX H added one" (hl regs = Some (Fixture.marker_addr + 1));
    print_endline "program steps: LXI H, MVI M and INX H step by step"

  let fast =
    [
      ("pause", paused);
      ("T-state steps", tstate_steps);
      ("instruction steps", instruction_steps);
      ("run to a breakpoint", run_to_break);
      ("frame step", frame_step);
    ]

  let slow = [ ("a run with no budget", unbounded_run); ("program steps", program_steps) ]
  let all = fast @ slow
end
