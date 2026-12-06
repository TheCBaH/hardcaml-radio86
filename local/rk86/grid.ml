(* A settled screen as the classes of its glyphs, 78 by 30 cells, row by row: a class is the lowest
   code that {!Glyph.render}s alike. [unmatched] is a cell of no glyph. *)
let columns = 78
let rows = 30
let unmatched = -1

type t = int array

let make fill : t = Array.make (columns * rows) fill
let get (g : t) ~row ~column = g.((row * columns) + column)
let set (g : t) ~row ~column v = g.((row * columns) + column) <- v

let to_string (g : t) =
  String.concat ""
    (List.init rows (fun row ->
         String.concat " " (List.init columns (fun column -> string_of_int (get g ~row ~column)))
         ^ "\n"))

let of_string s : t option =
  let lines = List.filter (fun l -> l <> "") (String.split_on_char '\n' s) in
  let cells =
    List.concat_map (fun l -> List.filter_map int_of_string_opt (String.split_on_char ' ' l)) lines
  in
  if List.length lines = rows && List.length cells = columns * rows then Some (Array.of_list cells)
  else None

(** The cells, as (row, column), where the grids differ. *)
let differences (a : t) (b : t) =
  List.filter_map
    (fun k -> if a.(k) <> b.(k) then Some (k / columns, k mod columns) else None)
    (List.init (columns * rows) Fun.id)

(** The two hex digits in row 0, columns 70 and 71, that the stamp program writes. *)
let stamp ~params (g : t) =
  let classes = Glyph.classes ~params in
  let digit column =
    let c = get g ~row:0 ~column in
    List.find_opt (fun d -> classes.(Char.code "0123456789ABCDEF".[d]) = c) (List.init 16 Fun.id)
  in
  match (digit 70, digit 71) with Some h, Some l -> Some ((h * 16) + l) | _ -> None
