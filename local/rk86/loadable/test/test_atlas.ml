(* Gate 4: the canvas's glyph rows, made from the font that the circuit holds, are the cells of
   Rk86.Glyph. *)
module Atlas = Rk86_web_core.Glyph_atlas
open Rk86_loadable_bench.Bench

let monitor = (0x4d, 0x1d, 0x99, 0x93)

let%expect_test "the canvas rows of the font in the circuit are the cells of Rk86.Glyph" =
  let t = create ~loadable:true () in
  start ~roms:(Rk86.Roms.monitor, Rk86.Roms.font) t;
  let font = String.init 1024 (fun a -> Char.chr (byte t Rk86.Rom.font_name a)) in
  (match Atlas.of_font font with
  | Ok (Font rows) ->
      let row code line = Char.code (Bytes.get rows ((code * Atlas.lines) + line)) in
      let same code = Array.init Atlas.lines (row code) = Rk86.Glyph.render ~params:monitor code in
      Printf.printf "%b %d\n" (List.for_all same (List.init 128 Fun.id)) (Bytes.length rows)
  | Ok (Unicode _) | Error _ -> print_endline "no rows");
  [%expect {| true 1280 |}]
