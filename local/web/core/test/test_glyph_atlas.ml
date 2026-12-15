module Atlas = Rk86_web_core.Glyph_atlas

let monitor = (0x4d, 0x1d, 0x99, 0x93)

let%expect_test "the rows are the cells of Rk86.Glyph" =
  (match Atlas.of_font Rk86.Roms.font with
  | Ok (Font rows) ->
      let row code line = Char.code (Bytes.get rows ((code * Atlas.lines) + line)) in
      let same code = Array.init Atlas.lines (row code) = Rk86.Glyph.render ~params:monitor code in
      Printf.printf "%b %d\n" (List.for_all same (List.init 128 Fun.id)) (Bytes.length rows)
  | Ok (Unicode _) | Error _ -> print_endline "no rows");
  let underlined = Rk86.Glyph.render ~lten:true ~params:monitor 0 in
  Printf.printf "%b %b\n" (Atlas.width = Rk86.Glyph.width)
    (underlined.(Atlas.underline) = (1 lsl Atlas.width) - 1);
  [%expect {|
    true 1280
    true true
    |}]

let%expect_test "another font and Unicode" =
  (match Atlas.of_font (String.make 1024 '\000') with
  | Error m -> print_endline m
  | Ok _ -> print_endline "taken");
  (match Atlas.unicode with
  | Unicode chars ->
      List.iter (fun code -> Printf.printf "%02x U+%04X\n" code chars.(code)) [ 0; 1; 0x41; 0x7f ]
  | Font _ -> ());
  [%expect
    {|
    not the RK86's font
    00 U+0020
    01 U+2598
    41 U+0041
    7f U+2588
    |}]
