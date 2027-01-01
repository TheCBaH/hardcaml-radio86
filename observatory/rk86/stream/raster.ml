type frame = {
  field : int option;
  first : Rk86_clock.t;
  cycle : Rk86_clock.t;
  rows : int;
  lines : int;
  columns : int;
  complete : bool;
  scans : Events.scan option array;
}

type t = Events.scan list (* of the field being scanned, newest first *)

let init = []

let scan f ~row ~line ~column =
  if row < f.rows && line < f.lines && column < f.columns then
    f.scans.((((row * f.lines) + line) * f.columns) + column)
  else None

let larger (m : int) = function Some n when n > m -> n | _ -> m

(* every known coordinate counts, also of a scan whose others are unknown *)
let rec extents rows lines columns = function
  | [] -> (rows + 1, lines + 1, columns + 1)
  | (s : Events.scan) :: l ->
      extents (larger rows s.row) (larger lines s.line) (larger columns s.column) l

let frame ~cycle ~field (l : Events.scan list) =
  let rows, lines, columns = extents (-1) (-1) (-1) l in
  let scans = Array.make (rows * lines * columns) None in
  let first, filled =
    List.fold_left
      (fun (first, filled) (s : Events.scan) ->
        match (s.row, s.line, s.column) with
        | Some r, Some n, Some c ->
            let k = (((r * lines) + n) * columns) + c in
            let filled = match scans.(k) with None -> filled + 1 | Some _ -> filled in
            scans.(k) <- Some s;
            (s.cycle, filled)
        | _ -> (first, filled))
      (cycle, 0) l
  in
  let complete = filled = Array.length scans in
  { field; first; cycle; rows; lines; columns; complete; scans }

let step t = function
  | Events.Crtc (Scan s) -> (s :: t, [])
  | Crtc (Frame { cycle; field }) -> ([], if t = [] then [] else [ frame ~cycle ~field t ])
  | Bus (Reset _) -> ([], [])
  | _ -> (t, [])

let codes f ~row =
  Array.init f.columns (fun column -> Option.bind (scan f ~row ~line:0 ~column) (fun s -> s.char))

let positions f =
  Seq.filter_map Fun.id (Array.to_seq f.scans)
  |> Seq.filter_map (fun (s : Events.scan) ->
      match (s.row, s.column) with Some r, Some c -> Some ((r, c), s) | _ -> None)

let cursor f =
  Seq.find_map
    (fun (at, (s : Events.scan)) -> if s.cursor = Some true then Some at else None)
    (positions f)

let cyrillic =
  [|
    "Ю";
    "А";
    "Б";
    "Ц";
    "Д";
    "Е";
    "Ф";
    "Г";
    "Х";
    "И";
    "Й";
    "К";
    "Л";
    "М";
    "Н";
    "О";
    "П";
    "Я";
    "Р";
    "С";
    "Т";
    "У";
    "Ж";
    "В";
    "Ь";
    "Ы";
    "З";
    "Ш";
    "Э";
    "Щ";
    "Ч";
    "█";
  |]

let glyph = function
  | None -> "~"
  | Some 0 -> " "
  | Some c when c < 0x20 -> "▒"
  | Some 0x24 -> "¤"
  | Some c when c < 0x60 -> String.make 1 (Char.chr c)
  | Some c when c < 0x80 -> cyrillic.(c - 0x60)
  | Some _ -> "?"

let line codes = String.concat "" (Array.to_list (Array.map glyph codes))

(* the cells that some line shows other than plainly *)
let marked f =
  let module Cells = Map.Make (struct
    type t = int * int

    let compare = compare
  end) in
  let add m (at, (s : Events.scan)) =
    let marks =
      (match s.attr with Some 0 | None -> [] | Some a -> [ Printf.sprintf "attr=%02x" a ])
      @ (if s.rvv = Some true then [ "reverse" ] else [])
      @ if s.hlgt = Some true then [ "highlight" ] else []
    in
    if marks = [] then m
    else
      Cells.update at
        (fun old -> Some (List.sort_uniq compare (marks @ Option.value old ~default:[])))
        m
  in
  Cells.bindings (Seq.fold_left add Cells.empty (positions f))

let text f =
  let number = function None -> "~" | Some n -> string_of_int n in
  let cursor = match cursor f with None -> "none" | Some (r, c) -> Printf.sprintf "%d,%d" r c in
  Printf.sprintf "field %s @%s-%s %dx%d, %d lines, cursor %s%s" (number f.field)
    (Rk86_clock.to_string f.first) (Rk86_clock.to_string f.cycle) f.columns f.rows f.lines cursor
    (if f.complete then "" else ", incomplete")
  :: List.init f.rows (fun row -> "|" ^ line (codes f ~row) ^ "|")
  @ List.map
      (fun ((r, c), marks) -> Printf.sprintf "  cell %d,%d: %s" r c (String.concat " " marks))
      (marked f)
