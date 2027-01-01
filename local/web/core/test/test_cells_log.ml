module Cells = Rk86_console_core.Cells
module Cells_log = Rk86_web_core.Cells_log
module Clock = Rk86_clock

let frame cycle code =
  let cell : Cells.cell =
    { code = Some code; blank = false; reverse = false; underline = false; highlight = false }
  in
  (Clock.of_int cycle, { Cells.rows = 1; columns = 1; cells = [| cell |]; cursor = None })

let%expect_test "every frame, in order" =
  let a = frame 10 1 and b = frame 20 2 and c = frame 30 3 in
  let show what recorded =
    Printf.printf "%s: %s\n" what
      (match Cells_log.same ~expected:[ a; b; c ] recorded with
      | Ok n -> Printf.sprintf "%d equal" n
      | Error m -> m)
  in
  show "all" [ a; b; c ];
  show "no first" [ b; c ];
  show "no middle" [ a; c ];
  show "no last" [ a; b ];
  show "none" [];
  show "one twice" [ a; b; b; c ];
  show "the last twice" [ a; b; c; c ];
  show "swapped" [ a; c; b ];
  show "another cell" [ a; frame 20 4; c ];
  show "another clock" [ a; frame 21 2; c ];
  [%expect
    {|
    all: 3 equal
    no first: the frame at 10 is missing
    no middle: the frame at 20 is missing
    no last: the frame at 30 is missing
    none: the frame at 10 is missing
    one twice: the frame at 20 is not expected
    the last twice: the frame at 30 is not expected
    swapped: the frame at 20 is missing
    another cell: the frame at 20 differs
    another clock: the frame at 20 is missing
    |}]
