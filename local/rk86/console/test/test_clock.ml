(* The loop reads no clock of its own: its slice follows the one it is given. *)
module Samples = Rk86_observe.Samples

(* an engine whose machine does nothing: batches without entries *)
module Idle = struct
  type t = { header : Samples.header; writer : Samples.Writer.t; mutable cycle : int }

  let create ~tier ?(watch = []) ?images:_ ~image:_ () =
    let header = Samples.header ~tier ~watch in
    { header; writer = Samples.Writer.create header; cycle = 0 }

  let header t = t.header
  let header_bytes t = Samples.Writer.header t.writer
  let apply _ _ = ()

  let run t ~clocks ?stop:_ () =
    t.cycle <- t.cycle + clocks;
    Samples.Writer.finish t.writer ~end_:t.cycle

  let cycle t = t.cycle
  let ram _ = None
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
