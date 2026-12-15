(* The sets of stops of the Cyclesim engine, the reference of the other engines (whose call scripts are
   compared with it): where a run ends, which stops it reports, and the fetch phase against what the
   decoder completes. *)
module Clock = Rk86_clock
module Samples = Rk86_observe.Samples
module Stop = Rk86_engine.Stop
module Fixture = Rk86_engine_fixture.Fixture
module E = Rk86_engine.Cyclesim_engine

let clocks = 20_000
let create ?(watch = []) () = E.create ~tier:Full ~watch ~images:Fixture.images ~image:"" ()
let cycle e = Clock.to_int (E.cycle e)

let names h =
  let kinds =
    Stop.
      [
        (Watched_fetch, "watched");
        (Ppi_read, "ppi");
        (Accepted_fetch, "accepted");
        (Break, "break");
        (Tick, "tick");
        (Frame, "frame");
      ]
  in
  match List.filter_map (fun (k, n) -> if Stop.mem h k then Some n else None) kinds with
  | [] -> "-"
  | l -> String.concat "+" l

let stop kinds = Stop.of_list kinds

(* [e] to clock [c], then a run of up to [n] clocks that stops at [kinds]: where it ended and the hits *)
let step e kinds n =
  let from = cycle e in
  ignore (E.run e ~clocks:n ~stop:(stop kinds) ());
  Printf.printf "+%d: %s\n" (cycle e - from) (names (E.hits e))

let until e c = if c > cycle e then ignore (E.run e ~clocks:(c - cycle e) ())

(* the opcode fetches the decoder completes in a run of [clocks] with no stop, and in each the first
   T-state at which DBIN is high *)
let reference =
  lazy
    (let e = create () in
     let feed, _ =
       Fixture.fold_decode (Rk86_engine.Decode.create ~resolve:Fixture.images (E.header e))
     in
     let batch = E.run e ~clocks () in
     let fetches = Fixture.fetches (feed batch) in
     let header = E.header e in
     let index name = Option.get (List.find_index (fun (n, _) -> n = name) header.roles) in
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
       fetches)

let third () = List.nth (Lazy.force reference) 2

let%expect_test "a step lands on the clock of its stop, and reports every stop that fired there" =
  let f, _ = third () in
  let first = Clock.to_int f.first in
  let e = create ~watch:[ f.addr ] () in
  until e first;
  step e [ Watched_fetch; Tick ] 64;
  step e [ Tick ] 9;
  step e [ Tick ] 9;
  step e [ Tick ] 8;
  step e [ Tick ] 1;
  step e [ Tick ] 1;
  step e [] 9;
  E.close e;
  [%expect
    {|
    +1: watched+tick
    +9: tick
    +9: tick
    +8: -
    +1: tick
    +1: -
    +9: -
    |}]

(* the clocks at which a run that stops at [kinds] ends, one past each hit, to clock [last] *)
let hit_clocks e kinds last =
  let rec go acc =
    if cycle e >= last then List.rev acc
    else begin
      ignore (E.run e ~clocks:(last - cycle e) ~stop:(stop kinds) ());
      if Stop.to_int (E.hits e) = 0 then List.rev acc else go ((cycle e - 1) :: acc)
    end
  in
  go []

let accepted_by_decoder ~last =
  List.filter_map
    (fun ((f : Fixture.fetch), _) ->
      if Clock.to_int f.accepted < last then Some (Clock.to_int f.accepted) else None)
    (Lazy.force reference)

let%expect_test
    "an accepted fetch is every fetch the decoder completes, and a break only its address" =
  let last = clocks - 100 in
  let expected = accepted_by_decoder ~last in
  let all = hit_clocks (create ()) [ Accepted_fetch ] last in
  Printf.printf "%d fetches by the decoder; %s\n" (List.length expected)
    (if all = expected then "every one is an accepted fetch" else "the accepted fetches differ");
  let f, _ = third () in
  let e = create () in
  E.set_break e f.addr true;
  let breaks = hit_clocks e [ Break ] last in
  let at_addr =
    List.filter_map
      (fun ((g : Fixture.fetch), _) ->
        if g.addr = f.addr && Clock.to_int g.accepted < last then Some (Clock.to_int g.accepted)
        else None)
      (Lazy.force reference)
  in
  Printf.printf "%d breaks at %04x; %s\n" (List.length breaks) f.addr
    (if breaks = at_addr then "the fetches at that address" else "other fetches");
  [%expect
    {|
    273 fetches by the decoder; every one is an accepted fetch
    1 breaks at f838; the fetches at that address
    |}]

(* the engine run to T1 of [f], and on to each of [cuts] in turn, with the break set after the first cut
   (on resume), or from the start when there is none *)
let cut ~cuts ~(f : Fixture.fetch) =
  let e = create () in
  if cuts = [] then E.set_break e f.addr true;
  until e (Clock.to_int f.first);
  List.iteri
    (fun i c ->
      until e c;
      if i = 0 then E.set_break e f.addr true)
    cuts;
  e

let%expect_test "a fetch cut at its SYNC and where DBIN is seen is accepted as an uncut one" =
  let f, seen = third () in
  let first = Clock.to_int f.first and accepted = Clock.to_int f.accepted in
  Printf.printf "T1 %d, DBIN seen at +%d, accepted at +%d\n" first (seen - first) (accepted - first);
  List.iter
    (fun cuts ->
      let e = cut ~cuts:(List.map (( + ) first) cuts) ~f in
      ignore (E.run e ~clocks:1_000 ~stop:(stop [ Accepted_fetch; Break ]) ());
      Printf.printf "cut at %s: ends at +%d, %s\n"
        (if cuts = [] then "none" else String.concat "," (List.map string_of_int cuts))
        (cycle e - 1 - first)
        (names (E.hits e)))
    [ []; [ 1 ]; [ 1; seen - first ]; [ 1; seen - first + 1 ]; [ accepted - first ] ];
  [%expect
    {|
    T1 174, DBIN seen at +9, accepted at +18
    cut at none: ends at +18, accepted+break
    cut at 1: ends at +18, accepted+break
    cut at 1,9: ends at +18, accepted+break
    cut at 1,10: ends at +18, accepted+break
    cut at 18: ends at +18, accepted+break
    |}]

let%expect_test "RESET or a load after DBIN is seen abandons the fetch" =
  let f, seen = third () in
  let accepted = Clock.to_int f.accepted in
  let after_cut what action =
    let e = create () in
    E.set_break e f.addr true;
    until e (seen + 1);
    let at = cycle e in
    action e;
    ignore (E.run e ~clocks:60_000 ~stop:(stop [ Accepted_fetch; Break ]) ());
    Printf.printf "%s at %d: the next stop at %d, %s; the abandoned fetch was accepted at %d\n" what
      at
      (cycle e - 1)
      (names (E.hits e))
      accepted
  in
  after_cut "reset" (fun e -> E.apply e Reset);
  after_cut "load" (fun e -> E.apply e (Load { sha256 = Fixture.program_sha; entry = 0 }));
  [%expect
    {|
    reset at 184: the next stop at 223, accepted; the abandoned fetch was accepted at 192
    load at 184: the next stop at 32991, accepted; the abandoned fetch was accepted at 192
    |}]
