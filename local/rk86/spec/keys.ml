(* The RK86's keys by name, at their places of the keyboard's matrix.

   The table is that of MAME's radio86 (mamedev/mame src/mame/ussr/radio86.cpp at ccc8b7d, INPUT_PORTS
   radio86: LINE0-7 are the scan lines and their bits the rows, bits 5-7 of LINE8 the modifiers).
   Emu80's (vpyk/emu80v4 6b19c0d, src/RkKeyboard.h, m_keyMatrix and m_ctrlKeyMatrixRk, which
   dist/rk86/rk86.conf selects with RkKeyboard) agrees with it. A key that types a character is named
   by the one it types in Latin without a modifier, the others by what they are: clear (STR), esc
   (AR2), lf (PS), enter (VK), bksp (ZB), shift (SS), ctrl (US) and ruslat (RUS/LAT). *)

(* by scan line, then row *)
let matrix =
  [|
    [| "home"; "clear"; "esc"; "f1"; "f2"; "f3"; "f4"; "f5" |];
    [| "tab"; "lf"; "enter"; "bksp"; "left"; "up"; "right"; "down" |];
    [| "0"; "1"; "2"; "3"; "4"; "5"; "6"; "7" |];
    [| "8"; "9"; ":"; ";"; ","; "-"; "."; "/" |];
    [| "@"; "A"; "B"; "C"; "D"; "E"; "F"; "G" |];
    [| "H"; "I"; "J"; "K"; "L"; "M"; "N"; "O" |];
    [| "P"; "Q"; "R"; "S"; "T"; "U"; "V"; "W" |];
    [| "X"; "Y"; "Z"; "["; "\\"; "]"; "^"; "space" |];
  |]

(* from bit 0 of the modifier inputs: bits 5, 6 and 7 of port C *)
let modifiers = [| "shift"; "ctrl"; "ruslat" |]

type key = Matrix of int  (** its bit of the matrix: 8 * line + row *) | Modifier of int

let find name =
  let index a = Array.find_index (String.equal name) a in
  match (index (Array.concat (Array.to_list matrix)), index modifiers) with
  | Some k, _ -> Some (Matrix k)
  | None, Some k -> Some (Modifier k)
  | None, None -> None
