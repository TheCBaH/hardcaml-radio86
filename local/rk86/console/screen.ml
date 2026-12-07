type t = {
  layout : (int * int * int * int) option;  (** the terminal and the area the cells below fill *)
  shown : string array;  (** by cell: its SGR and glyph *)
  status : string;
  cursor : (int * int) option;
}

let create () = { layout = None; shown = [||]; status = ""; cursor = None }
let forget t = { t with layout = None }
let area ~rows ~columns (g : Cells.t) = (min g.rows (max 0 (rows - 1)), min g.columns columns)

let sgr (c : Cells.cell) =
  Printf.sprintf "\027[0%s%s%sm"
    (if c.reverse then ";7" else "")
    (if c.underline then ";4" else "")
    (if c.highlight then ";1" else "")

let glyph (c : Cells.cell) = if c.blank then " " else Glyphs.of_code c.code

(* code points of a string that is UTF-8, cut to [n] and padded with spaces *)
let fit n s =
  let b = Buffer.create n in
  let count = ref 0 in
  String.iter
    (fun ch ->
      if Char.code ch land 0xc0 <> 0x80 then incr count;
      if !count <= n then Buffer.add_char b ch)
    s;
  Buffer.add_string b (String.make (max 0 (n - !count)) ' ');
  Buffer.contents b

let draw t ~rows ~columns ~status (g : Cells.t) =
  let h, w = area ~rows ~columns g in
  let full = t.layout <> Some (rows, columns, h, w) in
  let note =
    if h < g.rows || w < g.columns then
      Printf.sprintf "cropped %dx%d of %dx%d " w h g.columns g.rows
    else ""
  in
  let status = note ^ status in
  let out = Buffer.create 256 in
  if full then Buffer.add_string out "\027[0m\027[2J";
  let shown = if full then Array.make (h * w) "" else Array.copy t.shown in
  let current = ref "" in
  for r = 0 to h - 1 do
    let run = ref None in
    for c = 0 to w - 1 do
      let cell = Cells.cell g ~row:r ~column:c in
      let key = sgr cell ^ glyph cell in
      if shown.((r * w) + c) = key then run := None
      else begin
        shown.((r * w) + c) <- key;
        if !run <> Some (c - 1) then
          Buffer.add_string out (Printf.sprintf "\027[%d;%dH" (r + 1) (c + 1));
        let s = sgr cell in
        if s <> !current then begin
          Buffer.add_string out s;
          current := s
        end;
        Buffer.add_string out (glyph cell);
        run := Some c
      end
    done
  done;
  if Buffer.length out > 0 then Buffer.add_string out "\027[0m";
  if rows >= 2 && (full || status <> t.status) then
    Buffer.add_string out (Printf.sprintf "\027[%d;1H\027[0;7m%s\027[0m" rows (fit columns status));
  let cursor = match g.cursor with Some (r, c) when r < h && c < w -> Some (r, c) | _ -> None in
  if Buffer.length out > 0 || cursor <> t.cursor then
    begin match cursor with
    | Some (r, c) -> Buffer.add_string out (Printf.sprintf "\027[%d;%dH\027[?25h" (r + 1) (c + 1))
    | None -> Buffer.add_string out "\027[?25l"
    end;
  ({ layout = Some (rows, columns, h, w); shown; status; cursor }, Buffer.contents out)
