module Glyphs = Rk86_console_core.Glyphs

let width = 6
let lines = 10
let underline = 9

type t = Font of Bytes.t | Unicode of int array

(* the monitor's cells: blank first and last lines around the font's eight, whose dots are inverted *)
let dots font code line =
  if line = 0 || line = lines - 1 then 0
  else lnot (Char.code font.[(code * 8) + line - 1]) land ((1 lsl width) - 1)

let of_font font =
  if Rk86_spec.Sha1.hex font <> Rk86_spec.Rom_digests.font_sha1 then Error "not the RK86's font"
  else
    Ok (Font (Bytes.init (128 * lines) (fun i -> Char.chr (dots font (i / lines) (i mod lines)))))

let unicode =
  let code_point code =
    Uchar.to_int (Uchar.utf_decode_uchar (String.get_utf_8_uchar (Glyphs.of_code (Some code)) 0))
  in
  Unicode (Array.init 128 code_point)
