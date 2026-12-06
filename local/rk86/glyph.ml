let width = 6
let mask = (1 lsl width) - 1

let render ?(cursor = false) ?(lten = false) ?(vsp = false) ?(rvv = false) ~params:(_, _, p3, p4)
    code =
  if code < 0 || code > 0x7f then invalid_arg "Glyph.render: not a character code";
  let lines = (p3 land 0xf) + 1 and underline = p3 lsr 4 in
  let offset = p4 land 0x80 <> 0 and cursor_underline = p4 land 0x10 <> 0 in
  Array.init lines (fun line ->
      (* offset by one: a line shows the count of the line before it, the first the last count *)
      let count = if offset then (line + lines - 1) mod lines else line in
      let vsp = vsp || (underline > 7 && (line = 0 || line = lines - 1)) in
      let lten = line = underline && (lten || (cursor && cursor_underline)) in
      let rvv = rvv <> (cursor && not cursor_underline) in
      (* the font has three line address bits, and its dots are inverted *)
      let dots = lnot (Char.code Roms.font.[(code * 8) + (count land 7)]) land mask in
      let dots = if vsp then 0 else dots in
      let dots = if lten then mask else dots in
      if rvv then dots lxor mask else dots)

let classes ~params =
  let cells = Array.init 128 (render ~params) in
  Array.init 128 (fun code ->
      let rec first k = if cells.(k) = cells.(code) then k else first (k + 1) in
      first 0)
