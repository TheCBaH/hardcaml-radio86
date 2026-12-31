(* The loop reads no clock of its own: its slice follows the one it is given. *)
module Samples = Rk86_observe.Samples

(* an engine whose machine does nothing: batches without entries *)
module Idle = struct
  type t = {
    mutable header : Samples.header;
    writer : Samples.Writer.t;
    mutable cycle : Rk86_clock.t;
  }

  let create ~tier ?(watch = []) ?images:_ ~image:_ () =
    let header = Samples.header ~tier ~watch in
    { header; writer = Samples.Writer.create header; cycle = Rk86_clock.zero }

  let header t = t.header
  let header_bytes t = Samples.Writer.header t.writer
  let apply _ _ = ()

  let set_tier t tier =
    t.header <- Samples.header ~tier ~watch:t.header.watch;
    Samples.Writer.set_header t.writer t.header

  let run t ~clocks ?stop:_ () =
    t.cycle <- Rk86_clock.add_int t.cycle clocks;
    Samples.Writer.finish t.writer ~end_:t.cycle

  let hits _ = Rk86_session.Stop.none
  let set_break _ _ _ = ()
  let cycle t = t.cycle
  let ram _ = None
  let rom _ = None
  let shadowed _ = None
  let close _ = ()
end

module Loop = Rk86_console_core.Loop.Make (Idle)

let%expect_test "the slice follows the clock it is given" =
  let time = ref 0. and took = ref 0. in
  let now_ms () =
    let t = !time in
    time := t +. !took;
    t
  in
  let l = Loop.create ~now_ms () in
  List.iter
    (fun ms ->
      took := ms;
      let b = Loop.round l in
      Printf.printf "%g ms, %d clocks: the next slice is %d\n" ms b.clocks (Loop.slice l))
    [ 5.; 5.; 20.; 40. ];
  [%expect
    {|
    5 ms, 160000 clocks: the next slice is 320000
    5 ms, 320000 clocks: the next slice is 640000
    20 ms, 640000 clocks: the next slice is 320000
    40 ms, 320000 clocks: the next slice is 160000
    |}]

(* the slice times a budget in nanoseconds would pass an int of 32 bits *)
let%expect_test "the longest slice follows the clock" =
  let time = ref 0. in
  let now_ms () =
    let t = !time in
    time := t +. 40.;
    t
  in
  let l = Loop.create ~slice:4_000_000 ~now_ms () in
  let b = Loop.round l in
  Printf.printf "%g ms: the next slice is %d\n" b.ms (Loop.slice l);
  [%expect {| 40 ms: the next slice is 2000000 |}]

let%expect_test "a scripted item that is due is delivered once, without a run" =
  let l = Loop.create ~slice:100 ~adaptive:false ~now_ms:(fun () -> 0.) () in
  ignore (Loop.round l);
  let round () =
    let b = Loop.round l in
    let lines =
      List.map
        (fun (line : Rk86_engine.Session.line) -> Rk86_clock.to_string line.cycle)
        (Loop.lines l)
    in
    Printf.printf "%d clocks, to %s; lines at %s\n" b.clocks
      (Rk86_clock.to_string (Loop.cycle l))
      (String.concat " " lines)
  in
  List.iter
    (fun (name, at) ->
      print_endline name;
      Loop.script l ~at:(Rk86_clock.of_int at) (Rk86_console_core.Loop.Action (Checkpoint "due"));
      round ();
      round ())
    [ ("one clock past", 99); ("due now", 200) ];
  [%expect
    {|
    one clock past
    0 clocks, to 100; lines at 100
    100 clocks, to 200; lines at 100
    due now
    0 clocks, to 200; lines at 100 200
    100 clocks, to 300; lines at 100 200
    |}]
