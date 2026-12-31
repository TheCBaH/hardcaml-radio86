(* The registers at an accepted fetch, from the decoder of the Cyclesim engine's stream: at the first
   fetch of the cold boot, of a RESET and of a load, none in between, and what the instruction's own event
   says of them when it is complete. *)
module Clock = Rk86_clock
module Events = Rk86_observe.Events
module Stop = Rk86_engine.Stop
module Decode = Rk86_engine.Decode
module Fixture = Rk86_engine_fixture.Fixture
module E = Rk86_engine.Cyclesim_engine

type t = { e : E.t; mutable d : Decode.t; mutable events : Events.t list }

let start () =
  let e = E.create ~tier:Full ~images:Fixture.images ~image:"" () in
  { e; d = Decode.create ~resolve:Fixture.images (E.header e); events = [] }

let run t ?(stop = Stop.none) n =
  match Decode.batch t.d (E.run t.e ~clocks:n ~stop ()) with
  | Ok o -> t.events <- t.events @ o.events
  | Error m -> failwith m

let accept t = run t ~stop:(Stop.of_list [ Accepted_fetch ]) 100_000

(* the instructions of this epoch that are complete *)
let completed t ~epoch =
  List.length
    (List.filter
       (function
         | Events.Cpu { ev = Instr (Instruction i); _ } -> i.complete && i.epoch = epoch
         | _ -> false)
       t.events)

(* the snapshot against the fetch the decoder completed last, and then against the instruction *)
let show t what =
  match Decode.snapshot t.d with
  | None -> Printf.printf "%s: none\n" what
  | Some s ->
      let f = List.hd (List.rev (Fixture.fetches t.events)) in
      let seen = List.length t.events in
      Printf.printf
        "%s: pc %s the fetch, raw pc %s, clock %s the accepted one, epoch %d, %d complete in the \
         epoch\n"
        what
        (if s.pc = f.addr then "is" else "is not")
        (match s.raw_pc with Some p when p = (s.pc + 1) land 0xffff -> "pc + 1" | _ -> "other")
        (if Clock.equal s.cycle f.accepted then "is" else "is not")
        s.epoch (completed t ~epoch:s.epoch);
      run t 3_000;
      let later = List.filteri (fun i _ -> i >= seen) t.events in
      let own =
        List.find_map
          (function
            | Events.Cpu { ev = Instr (Instruction i); _ }
              when i.pc = Some s.pc && i.epoch = s.epoch ->
                Some i.before
            | _ -> None)
          later
      in
      Printf.printf "  registers %s the instruction's\n"
        (if own = Some (Some s.regs) then "equal" else "differ from")

let%expect_test "the first fetch of the cold boot, after RESET and after a load" =
  let t = start () in
  show t "before any fetch";
  accept t;
  show t "cold boot";
  accept t;
  accept t;
  E.apply t.e Reset;
  run t 2;
  show t "RESET, between ticks";
  run t 3;
  show t "RESET window";
  accept t;
  show t "after RESET";
  E.apply t.e (Load { sha256 = Fixture.program_sha; entry = 0 });
  run t 1_000;
  show t "load";
  run t 30_000;
  show t "load, paused";
  accept t;
  show t "after the load";
  [%expect
    {|
    before any fetch: none
    cold boot: pc is the fetch, raw pc pc + 1, clock is the accepted one, epoch 0, 0 complete in the epoch
      registers equal the instruction's
    RESET, between ticks: none
    RESET window: none
    after RESET: pc is the fetch, raw pc pc + 1, clock is the accepted one, epoch 1, 0 complete in the epoch
      registers equal the instruction's
    load: none
    load, paused: none
    after the load: pc is the fetch, raw pc pc + 1, clock is the accepted one, epoch 2, 0 complete in the epoch
      registers equal the instruction's
    |}]

let switch t tier =
  let ram = Option.get (E.ram t.e) in
  E.set_tier t.e tier;
  t.d <-
    Decode.retier t.d (E.header t.e) ~ram:(String.init Rk86.Ram.words (fun a -> Char.chr (ram a)))

let%expect_test "after a switch of tier there are no registers until the next accepted fetch" =
  let t = start () in
  accept t;
  switch t Console;
  run t 3_000;
  show t "console";
  switch t Full;
  show t "full again";
  accept t;
  show t "the next fetch";
  [%expect
    {|
    console: none
    full again: none
    the next fetch: pc is the fetch, raw pc pc + 1, clock is the accepted one, epoch 0, 0 complete in the epoch
      registers equal the instruction's
    |}]
