(* The drawn character of each pseudographic code against the font's glyph, reduced to a 2x4 grid of
   3x2-dot areas: pass/fail only, no glyph is printed. *)
open Rk86_console_lib

let params = Rk86.Mame.params

(* dots lit in each area, row-major: the interior lines of the cell, as the renderer reduces them *)
let areas code =
  let cell = Rk86.Glyph.render ~params code in
  let lines = Array.length cell in
  let interior = Array.sub cell 1 (lines - 2) in
  assert (Array.length interior = 8);
  Array.init 8 (fun i ->
      let r = i / 2 and c = i mod 2 in
      let n = ref 0 in
      for l = 0 to 1 do
        for d = 0 to 2 do
          if (interior.((2 * r) + l) lsr (5 - (3 * c) - d)) land 1 = 1 then incr n
        done
      done;
      !n)

(* where each drawn character puts ink, row by row (left, right); a block element fills an area
   completely or not at all *)
let footprint = function
  | " " -> "00 00 00 00"
  | "▘" -> "10 10 00 00"
  | "▝" -> "01 01 00 00"
  | "▀" -> "11 11 00 00"
  | "▗" -> "00 00 01 01"
  | "▚" -> "10 10 01 01"
  | "▐" -> "01 01 01 01"
  | "▜" -> "11 11 01 01"
  | "▖" -> "00 00 10 10"
  | "▌" -> "10 10 10 10"
  | "▞" -> "01 01 10 10"
  | "▛" -> "11 11 10 10"
  | "▄" -> "00 00 11 11"
  | "▙" -> "10 10 11 11"
  | "▟" -> "01 01 11 11"
  | "█" -> "11 11 11 11"
  | "✿" | "↑" | "│" | "▼" -> "11 11 11 11"
  | "⌐" -> "01 11 11 11"
  | "─" -> "00 11 11 00"
  | "◀" -> "10 11 11 10"
  | "▶" -> "01 11 11 01"
  | s -> failwith ("no footprint for " ^ s)

let is_block s = String.length s = 3 && s.[0] = '\xe2' && s.[1] = '\x96' && s.[2] < '\xa0'

let observed code =
  let a = areas code in
  String.concat " "
    (List.init 4 (fun r -> String.init 2 (fun c -> if a.((2 * r) + c) >= 2 then '1' else '0')))

let whole code = Array.for_all (fun n -> n = 0 || n = 6) (areas code)

let%expect_test "every pseudographic matches the font's coverage" =
  let bad =
    List.filter
      (fun code ->
        let s = Glyphs.of_code (Some code) in
        footprint s <> observed code || (is_block s && not (whole code)))
      (List.init 0x1f (fun i -> i + 1))
  in
  Printf.printf "mismatches:%s\n" (String.concat "" (List.map (Printf.sprintf " %02X") bad));
  [%expect {| mismatches: |}]

let%expect_test "a filled block is drawn only for a glyph that is filled" =
  let drawn =
    List.filter (fun code -> Glyphs.of_code (Some code) = "█") (List.init 0x1f (fun i -> i + 1))
  in
  Printf.printf "%b\n" (List.for_all (fun code -> Array.for_all (( = ) 6) (areas code)) drawn);
  [%expect {| true |}]

let%expect_test "other codes are unchanged" =
  Printf.printf "%b\n"
    (Glyphs.of_code (Some 0x41) = "A" && Glyphs.of_code (Some 0) = " " && Glyphs.of_code None = "~");
  [%expect {| true |}]
