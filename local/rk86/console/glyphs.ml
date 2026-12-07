(* Codes 01-1F: the block elements for the quadrant glyphs, a space for the blank ones; the rest are
   the nearest single-column characters. The starting point is rk86-js's character map. *)
let pseudographics =
  [|
    " ";
    "▘";
    "▝";
    "▀";
    "▗";
    "▚";
    "▐";
    "▜";
    " ";
    "✿";
    " ";
    "↑";
    " ";
    " ";
    "◀";
    "▼";
    "▖";
    "▌";
    "▞";
    "▛";
    "▄";
    "▙";
    "▟";
    "█";
    " ";
    " ";
    " ";
    "│";
    "─";
    "▶";
    "⌐";
    " ";
  |]

let of_code = function
  | Some c when c > 0 && c < 0x20 -> pseudographics.(c)
  | code -> Rk86_observe.Raster.glyph code
