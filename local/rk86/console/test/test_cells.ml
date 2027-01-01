(* Cells.of_frame goes over the lines of a cell once; the reference is its first version, a list for each
   question. *)
module Clock = Rk86_clock
module Cells = Rk86_console_core.Cells
module Events = Rk86_observe.Events
module Raster = Rk86_observe.Raster
module Gen = QCheck2.Gen

let reference (f : Raster.frame) : Cells.t option =
  if not f.complete then None
  else
    let scans ~row ~column lines =
      List.filter_map (fun line -> Raster.scan f ~row ~line ~column) lines
    in
    let on get l = List.length (List.filter (fun s -> get s = Some true) l) in
    let all_lines = List.init f.lines Fun.id and inner = Cells.contributing ~lines:f.lines in
    let cursor = ref None in
    let cells =
      Array.init (f.rows * f.columns) (fun i ->
          let row = i / f.columns and column = i mod f.columns in
          let every = scans ~row ~column all_lines and decisive = scans ~row ~column inner in
          let n = List.length decisive in
          if !cursor = None && on (fun (s : Events.scan) -> s.cursor) every > 0 then
            cursor := Some (row, column);
          {
            Cells.code = List.find_map (fun (s : Events.scan) -> s.char) every;
            blank = n > 0 && on (fun (s : Events.scan) -> s.vsp) decisive = n;
            reverse = 2 * on (fun (s : Events.scan) -> s.rvv) decisive > n;
            underline = on (fun (s : Events.scan) -> s.lten) every > 0;
            highlight = on (fun (s : Events.scan) -> s.hlgt) every > 0;
          })
    in
    Some { rows = f.rows; columns = f.columns; cells; cursor = !cursor }

let blank_scan : Events.scan =
  {
    cycle = Clock.zero;
    field = Some 1;
    row = None;
    line = None;
    column = None;
    char = Some 0x41;
    attr = None;
    vsp = Some false;
    lten = Some false;
    rvv = Some false;
    hlgt = Some false;
    cursor = Some false;
  }

let frame ?(complete = true) ~rows ~lines ~columns scans : Raster.frame =
  { field = Some 1; first = Clock.zero; cycle = Clock.zero; rows; lines; columns; complete; scans }

let frames =
  let open Gen in
  let flag = oneof_weighted [ (1, pure None); (4, pure (Some false)); (5, pure (Some true)) ] in
  let rare = oneof_weighted [ (20, pure (Some false)); (1, pure None); (1, pure (Some true)) ] in
  let scan =
    let* char = oneof [ pure None; pure (Some 0); map Option.some (int_range 1 0x7f) ] in
    let* vsp = flag and* rvv = flag and* lten = rare and* hlgt = rare and* cursor = rare in
    pure { blank_scan with char; vsp; rvv; lten; hlgt; cursor }
  in
  let* rows = int_range 0 4 and* lines = int_range 1 12 and* columns = int_range 0 5 in
  let* scans =
    array_size
      (pure (rows * lines * columns))
      (oneof_weighted [ (20, map Option.some scan); (1, pure None) ])
  in
  let* complete = oneof_weighted [ (9, pure true); (1, pure false) ] in
  pure (frame ~complete ~rows ~lines ~columns scans)

let%test_unit "as the reference" =
  QCheck2.Test.check_exn
    (QCheck2.Test.make ~name:"cells" ~count:3000 frames (fun f -> Cells.of_frame f = reference f))

let%expect_test "fixed cases" =
  (* one row of cells, each the list of its lines *)
  let show what cells =
    let lines = List.length (List.hd cells) and columns = List.length cells in
    let f =
      frame ~rows:1 ~lines ~columns
        (Array.init (lines * columns) (fun i ->
             Some (List.nth (List.nth cells (i mod columns)) (i / columns))))
    in
    let given = Option.get (Cells.of_frame f) in
    assert (Some given = reference f);
    Printf.printf "%s:" what;
    Array.iter
      (fun (c : Cells.cell) ->
        let mark on name = if on then " " ^ name else "" in
        Printf.printf " [%s%s%s%s%s]"
          (match c.code with Some c -> Printf.sprintf "%02x" c | None -> "-")
          (mark c.blank "blank") (mark c.reverse "reverse") (mark c.underline "underline")
          (mark c.highlight "highlight"))
      given.cells;
    (match given.cursor with Some (r, c) -> Printf.printf " cursor %d,%d" r c | None -> ());
    print_newline ()
  in
  let p = blank_scan in
  let dark = { p with vsp = Some true }
  and inverse = { p with rvv = Some true }
  and lit = { p with lten = Some true }
  and cursor = { p with cursor = Some true } in
  show "a tie is not reverse" [ [ p; inverse; p; p; inverse; p ] ];
  show "most of the inner lines" [ [ p; inverse; inverse; p; p ] ];
  show "blank only at the edges" [ [ dark; p; p; dark ] ];
  show "blank but at the edges" [ [ p; dark; dark; p ] ];
  show "underline on an edge line" [ [ p; p; p; lit ] ];
  show "the first cursor of two" [ [ p; p; p ]; [ p; cursor; p ]; [ cursor; p; p ] ];
  show "one line" [ [ dark ]; [ inverse ] ];
  show "two lines" [ [ dark; dark ]; [ dark; p ]; [ inverse; p ] ];
  show "three lines" [ [ dark; p; dark ]; [ p; dark; p ] ];
  show "the first code known" [ [ { p with char = None }; { p with char = Some 0 }; p ] ];
  [%expect
    {|
    a tie is not reverse: [41]
    most of the inner lines: [41 reverse]
    blank only at the edges: [41]
    blank but at the edges: [41 blank]
    underline on an edge line: [41 underline]
    the first cursor of two: [41] [41] [41] cursor 0,1
    one line: [41 blank] [41 reverse]
    two lines: [41 blank] [41] [41]
    three lines: [41] [41 blank]
    the first code known: [00]
    |}]
