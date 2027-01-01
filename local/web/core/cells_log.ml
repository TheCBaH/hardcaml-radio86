module Cells = Rk86_console_core.Cells
module Clock = Rk86_clock

let no_code = 0xff

let attributes (c : Cells.cell) =
  Bool.to_int c.blank
  lor (Bool.to_int c.reverse lsl 1)
  lor (Bool.to_int c.underline lsl 2)
  lor (Bool.to_int c.highlight lsl 3)

let pack (t : Cells.t) =
  let bytes f = Bytes.init (Array.length t.cells) (fun i -> Char.chr (f t.cells.(i))) in
  (bytes (fun c -> Option.value c.code ~default:no_code), bytes attributes)

let cell code attr : Cells.cell =
  {
    code = (if code = no_code then None else Some code);
    blank = attr land 1 <> 0;
    reverse = attr land 2 <> 0;
    underline = attr land 4 <> 0;
    highlight = attr land 8 <> 0;
  }

let hex b =
  String.concat ""
    (List.init (Bytes.length b) (fun i -> Printf.sprintf "%02x" (Char.code (Bytes.get b i))))

let unhex n s =
  let digit = function
    | '0' .. '9' as c -> Some (Char.code c - Char.code '0')
    | 'a' .. 'f' as c -> Some (Char.code c - Char.code 'a' + 10)
    | _ -> None
  in
  if String.length s <> 2 * n then None
  else
    let a =
      Array.init n (fun i ->
          match (digit s.[2 * i], digit s.[(2 * i) + 1]) with
          | Some h, Some l -> (h * 16) + l
          | _ -> -1)
    in
    if Array.mem (-1) a then None else Some a

let line cycle (t : Cells.t) =
  let codes, attrs = pack t in
  let cursor = match t.cursor with Some (r, c) -> Printf.sprintf "%d,%d" r c | None -> "-" in
  Printf.sprintf "%s %d %d %s %s %s" (Clock.to_string cycle) t.rows t.columns cursor (hex codes)
    (hex attrs)

let frame text =
  let ( let* ) = Option.bind in
  match String.split_on_char ' ' text with
  | [ cycle; rows; columns; cursor; codes; attrs ] ->
      let* cycle = Clock.of_string cycle in
      let* rows = int_of_string_opt rows in
      let* columns = int_of_string_opt columns in
      (* the CRTC's limits, which keep the product small *)
      let* () = if rows > 0 && rows <= 64 && columns > 0 && columns <= 80 then Some () else None in
      let* cursor =
        match String.split_on_char ',' cursor with
        | [ "-" ] -> Some None
        | [ r; c ] ->
            let* r = int_of_string_opt r in
            let* c = int_of_string_opt c in
            Some (Some (r, c))
        | _ -> None
      in
      let* codes = unhex (rows * columns) codes in
      let* attrs = unhex (rows * columns) attrs in
      let cells = Array.map2 cell codes attrs in
      Some (cycle, { Cells.rows; columns; cells; cursor })
  | _ -> None

let parse text =
  let lines = String.split_on_char '\n' text in
  let lines = match List.rev lines with "" :: rest -> List.rev rest | _ -> lines in
  let rec go n frames = function
    | [] -> Ok (List.rev frames)
    | l :: rest -> (
        match frame l with
        | Some f -> go (n + 1) (f :: frames) rest
        | None -> Error (Printf.sprintf "line %d: not a frame" n))
  in
  go 1 [] lines

let same ~expected recorded =
  let wrong cycle what = Error (Printf.sprintf "the frame at %s %s" (Clock.to_string cycle) what) in
  let rec go n expected recorded =
    match (expected, recorded) with
    | [], [] -> Ok n
    | (e, _) :: _, [] -> wrong e "is missing"
    | [], (r, _) :: _ -> wrong r "is not expected"
    | (e, _) :: _, (r, _) :: _ when Clock.O.(e < r) -> wrong e "is missing"
    | (e, _) :: _, (r, _) :: _ when Clock.O.(r < e) -> wrong r "is not expected"
    | (e, x) :: _, (_, y) :: _ when x <> y -> wrong e "differs"
    | _ :: expected, _ :: recorded -> go (n + 1) expected recorded
  in
  go 0 expected recorded
