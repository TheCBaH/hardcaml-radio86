(* What a loop's rounds and its memory reads give (design 5.5): a round of bounded length, and the views of
   Loop.mem against what the engine reads. Each scenario fails with a message and prints one line when it
   holds, so the same text serves every engine. *)
module Clock = Rk86_clock
module Decode = Rk86_engine.Decode
module Events = Rk86_observe.Events
module Fixture = Rk86_engine_fixture.Fixture
module Stop = Rk86_engine.Stop
open Rk86_console_lib

let clock = Clock.to_int

(* an engine that tells nothing of its memory *)
module Hide (E : Rk86_engine.Engine.S) = struct
  include E

  let ram _ = None
  let rom _ = None
  let shadowed _ = None
end

let fail fmt = Printf.ksprintf failwith fmt
let check what ok = if not ok then fail "%s" what

(* the events of the first [clocks] of the cold boot in the full tier, decoded apart *)
let probe (module E : Rk86_engine.Engine.S) clocks =
  let e = E.create ~tier:Full ~images:Fixture.images ~image:"" () in
  let d = Decode.create ~resolve:Fixture.images (E.header e) in
  let events =
    match Decode.batch d (E.run e ~clocks ()) with
    | Ok o -> o.events
    | Error m -> fail "probe: %s" m
  in
  E.close e;
  events

let instructions events =
  List.filter_map
    (function Events.Cpu { ev = Instr (Instruction i); _ } -> Some i | _ -> None)
    events

(* the first fetch from the third whose address no other fetch has *)
let unique (fetches : Fixture.fetch list) =
  List.find
    (fun (f : Fixture.fetch) ->
      List.length (List.filter (fun (g : Fixture.fetch) -> g.addr = f.addr) fetches) = 1)
    (List.filteri (fun i _ -> i >= 2) fetches)

module Mem (E : Rk86_engine.Engine.S) = struct
  module H = Harness.Make (E)
  module L = H.L

  let ram_image = Rk86_spec.Ram.image Fixture.program

  (* what the engine says at a clock, read from an engine of its own *)
  let capabilities clocks =
    let e = E.create ~tier:Console ~images:Fixture.images ~image:Fixture.program () in
    if clocks > 0 then ignore (E.run e ~clocks ());
    let caps = (Option.is_some (E.ram e), Option.is_some (E.rom e), E.shadowed e) in
    E.close e;
    caps

  let addresses =
    [ 0; 1; 29; 30; 0xfff; 0x1000; 0x7fff; 0x8000; 0xa000; 0xefff; 0xf000; 0xf001 ]
    @ [ 0xf090; 0xf7ff; 0xf800; 0xf890; 0xffff ]

  let expected view ~ram ~rom ~shadowed a =
    let ram a = if ram then Loop.Byte (Char.code ram_image.[a]) else Loop.Unavailable in
    let rom a = if rom then Loop.Byte (Char.code Rk86.Roms.monitor.[a]) else Loop.Unavailable in
    match view with
    | Loop.Physical ->
        if a < 0x8000 then ram a else if a >= 0xf800 then rom (a - 0xf800) else Loop.Unavailable
    | Loop.Cpu -> (
        if a >= 0xf000 then rom (a land 0x7ff)
        else if a >= 0x8000 then Loop.Io
        else if a >= 0x1000 then ram a
        else
          match shadowed with
          | Some true -> rom (a land 0x7ff)
          | Some false -> ram a
          | None -> Loop.Unavailable)

  let agree what h clocks =
    let ram, rom, shadowed = capabilities clocks in
    let l = H.loop h in
    let before = L.cycle l in
    List.iter
      (fun view ->
        List.iter
          (fun a ->
            let got = (L.mem l view ~addr:a ~len:1).(0) in
            if got <> expected view ~ram ~rom ~shadowed a then
              fail "%s: the byte at %04x differs from what the engine reads" what a)
          addresses)
      [ Loop.Physical; Loop.Cpu ];
    check (what ^ ": reading leaves the clock alone") (Clock.equal before (L.cycle l));
    shadowed

  let run () =
    let fetches = Fixture.fetches (probe (module E) 60_000) in
    let released = clock (List.nth fetches 1).accepted + 50 in
    let h = H.create ~tier:Console ~image:Fixture.program () in
    let l = H.loop h in
    let first = agree "at the start" h 0 in
    while clock (L.cycle l) < released do
      ignore (L.round ~limit:(released - clock (L.cycle l)) l)
    done;
    let later = agree "after the first fetch of the ROM" h released in
    check "the low window is the ROM, then the RAM"
      (first = None || (first = Some true && later = Some false));
    check "a read past the end is refused"
      (match L.mem l Loop.Cpu ~addr:0xffff ~len:2 with
      | _ -> false
      | exception Invalid_argument _ -> true);
    print_endline "memory: both views read what the engine reads"
end

module Make (E : Rk86_engine.Engine.S) = struct
  module H = Harness.Make (E)
  module L = H.L
  module M = Mem (E)
  module M_hidden = Mem (Hide (E))

  let cycle l = clock (L.cycle l)

  let limit () =
    let h = H.create ~tier:Console () in
    let l = H.loop h in
    L.set_slice l 250_000;
    H.script h ~at:100 (Tap (Inject.key "A"));
    let b = L.round ~limit:100 l in
    check "the round ends at its limit" (b.clocks = 100 && cycle l = 100);
    check "no stop to report" (Stop.to_int b.hits = 0);
    check "the request is delivered" (Inject.queued (H.inject h) = 1);
    let b = L.round ~limit:1 l in
    check "the next round goes on" (b.clocks = 1 && cycle l = 101);
    check "the request is delivered once" (Inject.queued (H.inject h) = 1);
    check "a limit of nothing is refused"
      (match L.round ~limit:0 l with _ -> false | exception Invalid_argument _ -> true);
    print_endline
      "round limit: shorter than the slice, the input on its last clock is delivered once"

  let mem () =
    M.run ();
    M_hidden.run ()

  let fast = [ ("memory", mem); ("round limit", limit) ]
end
