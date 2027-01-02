(* Raster.step builds a field from its scans; the reference is its first version, a fold for each extent. *)
module Clock = Rk86_clock
module Events = Rk86_observe.Events
module Raster = Rk86_observe.Raster
module Gen = QCheck2.Gen

let reference ~cycle ~field (l : Events.scan list) : Raster.frame =
  let extent get =
    1 + List.fold_left (fun m s -> max m (Option.value (get s) ~default:(-1))) (-1) l
  in
  let rows = extent (fun s -> s.row)
  and lines = extent (fun s -> s.line)
  and columns = extent (fun s -> s.column) in
  let scans = Array.make (rows * lines * columns) None in
  let first, filled =
    List.fold_left
      (fun (first, filled) (s : Events.scan) ->
        match (s.row, s.line, s.column) with
        | Some r, Some n, Some c ->
            let k = (((r * lines) + n) * columns) + c in
            let filled = if scans.(k) = None then filled + 1 else filled in
            scans.(k) <- Some s;
            (s.cycle, filled)
        | _ -> (first, filled))
      (cycle, 0) l
  in
  let complete = filled = Array.length scans in
  { field; first; cycle; rows; lines; columns; complete; scans }

let scan cycle (row, line, column) : Events.scan =
  {
    cycle = Clock.of_int cycle;
    field = Some 1;
    row;
    line;
    column;
    (* tells scans of one place apart *)
    char = Some (cycle land 0x7f);
    attr = None;
    vsp = None;
    lten = None;
    rvv = None;
    hlgt = None;
    cursor = None;
  }

let strobe cycle = Events.Crtc (Frame { cycle = Clock.of_int cycle; field = Some 1 })

(* the fields of the scans at these places, a clock each, before a strobe *)
let fields places =
  let scans = List.mapi (fun i p -> scan i p) places in
  let end_ = List.length places in
  let t = List.fold_left (fun t s -> fst (Raster.step t (Crtc (Scan s)))) Raster.init scans in
  ( snd (Raster.step t (strobe end_)),
    if scans = [] then []
    else [ reference ~cycle:(Clock.of_int end_) ~field:(Some 1) (List.rev scans) ] )

(* all places of a small field in order, some left out, sent twice, moved or without a coordinate *)
let places =
  let open Gen in
  let* rows = int_range 1 4 and* lines = int_range 1 4 and* columns = int_range 1 4 in
  let all =
    List.init
      (rows * lines * columns)
      (fun i -> (Some (i / columns / lines), Some (i / columns mod lines), Some (i mod columns)))
  in
  let blur (r, l, c) =
    oneof_weighted
      [
        (1, pure (None, l, c));
        (1, pure (r, None, c));
        (1, pure (r, l, None));
        (1, pure (None, None, None));
      ]
  in
  let change p =
    oneof_weighted
      [
        (30, pure [ p ]);
        (1, pure []);
        (1, pure [ p; p ]);
        (1, map (fun p -> [ p ]) (blur p));
        (1, map (fun q -> [ p; q ]) (oneof_list all));
      ]
  in
  let* changed = bool in
  if changed then map List.concat (flatten_list (List.map change all)) else pure all

let%test_unit "as the reference" =
  QCheck2.Test.check_exn
    (QCheck2.Test.make ~name:"frame" ~count:2000 places (fun p ->
         let given, expected = fields p in
         given = expected))

let%expect_test "fixed cases" =
  let show what places =
    let given, expected = fields places in
    assert (given = expected);
    Printf.printf "%s:" what;
    List.iter
      (fun (f : Raster.frame) ->
        Printf.printf " %dx%dx%d%s from %s, chars" f.rows f.lines f.columns
          (if f.complete then "" else " incomplete")
          (Clock.to_string f.first);
        Array.iter
          (fun (s : Events.scan option) ->
            print_string
              (match s with Some { char = Some c; _ } -> Printf.sprintf " %d" c | _ -> " -"))
          f.scans)
      given;
    print_newline ()
  in
  let at r l c = (Some r, Some l, Some c) in
  show "no scans" [];
  show "two columns" [ at 0 0 0; at 0 0 1 ];
  show "the oldest of two at a place stays" [ at 0 0 0; at 0 0 1; at 0 0 0 ];
  show "a place is missing" [ at 0 0 0; at 0 1 1 ];
  show "a scan that knows only its row counts" [ at 0 0 0; (Some 1, None, None) ];
  show "a scan that knows only its line counts" [ at 0 0 0; (None, Some 2, None) ];
  show "nothing known" [ (None, None, None) ];
  [%expect
    {|
    no scans:
    two columns: 1x1x2 from 0, chars 0 1
    the oldest of two at a place stays: 1x1x2 from 0, chars 0 1
    a place is missing: 1x2x2 incomplete from 0, chars 0 - - 1
    a scan that knows only its row counts: 2x1x1 incomplete from 0, chars 0 -
    a scan that knows only its line counts: 1x3x1 incomplete from 0, chars 0 - -
    nothing known: 0x0x0 from 1, chars
    |}]

let%expect_test "RESET drops the field" =
  let step (t, out) e =
    let t, l = Raster.step t e in
    (t, out @ l)
  in
  let crtc i p = Events.Crtc (Scan (scan i p)) in
  let at c = (Some 0, Some 0, Some c) in
  let _, out =
    List.fold_left step (Raster.init, [])
      [
        crtc 0 (at 0);
        crtc 1 (at 1);
        Bus (Reset { cycle = Clock.of_int 2; epoch = 1 });
        strobe 3;
        crtc 4 (at 0);
        strobe 5;
        strobe 6;
      ]
  in
  List.iter
    (fun (f : Raster.frame) ->
      Printf.printf "%dx%dx%d %s-%s\n" f.rows f.lines f.columns (Clock.to_string f.first)
        (Clock.to_string f.cycle))
    out;
  [%expect {| 1x1x1 4-5 |}]
