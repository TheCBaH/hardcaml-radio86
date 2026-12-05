(* Cells under the monitor's CRTC parameters and variations of them. The dots are font bytes: only
   counts, a hash and verdicts are printed. *)

open Rk86

let monitor = (0x4d, 0x1d, 0x99, 0x93)
let codes = List.init 128 Fun.id

(* line [n] of [code] in the font, as lit dots *)
let font code n = lnot (Char.code Roms.font.[(code * 8) + n]) land 0x3f
let every f = Printf.printf "%b\n" (List.for_all f codes)

let%expect_test "glyph_render" =
  let cells = List.map (Glyph.render ~params:monitor) codes in
  Printf.printf "distinct %d\n" (List.length (List.sort_uniq compare cells));
  let digits = "0123456789ABCDEF" in
  let templates =
    List.init 16 (fun i -> Glyph.render ~params:monitor (Char.code digits.[i]))
    |> List.concat_map (fun cell -> List.map Char.chr (Array.to_list cell))
  in
  Printf.printf "hex digits: %d lines, SHA-256 %s\n" (List.length templates)
    (I8080_trace.Sha256.hex (String.of_seq (List.to_seq templates)));
  (* ten lines: blank, the font's eight through the offset line counter, blank *)
  every (fun c ->
      Glyph.render ~params:monitor c
      = Array.init 10 (fun line -> if line = 0 || line = 9 then 0 else font c (line - 1)));
  [%expect
    {|
    distinct 108
    hex digits: 160 lines, SHA-256 4632666cf958d0886feed047de1f64e0770b6d510e2ea8fc55f65b284edd947f
    true
    |}]

let%expect_test "glyph_render line counter and blanking" =
  (* an underline on line 7 blanks nothing: the first line shows count 9, the last count 8 *)
  every (fun c ->
      Glyph.render ~params:(0x4d, 0x1d, 0x79, 0x93) c
      = Array.init 10 (fun line -> font c (if line = 0 then 1 else (line - 1) land 7)));
  (* without the offset the count is the line *)
  every (fun c ->
      Glyph.render ~params:(0x4d, 0x1d, 0x79, 0x13) c
      = Array.init 10 (fun line -> font c (line land 7)));
  [%expect {|
    true
    true
    |}]

let%expect_test "glyph_render attributes" =
  let check ?cursor ?lten ?vsp ?rvv ?(params = monitor) expected =
    every (fun c ->
        let plain = Glyph.render ~params c in
        Glyph.render ?cursor ?lten ?vsp ?rvv ~params c = Array.mapi expected plain)
  in
  let underlined line dots = if line = 9 then 0x3f else dots in
  (* the monitor's cursor is an underline, on a line that is otherwise blanked *)
  check ~cursor:true underlined;
  check ~lten:true underlined;
  check ~vsp:true (fun _ _ -> 0);
  check ~vsp:true ~lten:true (fun line _ -> underlined line 0);
  check ~rvv:true (fun _ dots -> dots lxor 0x3f);
  check ~vsp:true ~rvv:true (fun _ _ -> 0x3f);
  (* a block cursor reverses the cell, and twice reversed is plain *)
  let block = (0x4d, 0x1d, 0x99, 0x83) in
  check ~params:block ~cursor:true (fun _ dots -> dots lxor 0x3f);
  check ~params:block ~cursor:true ~rvv:true (fun _ dots -> dots);
  [%expect {|
    true
    true
    true
    true
    true
    true
    true
    true
    |}]
