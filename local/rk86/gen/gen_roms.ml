(* gen_roms RK86.ROM SGR.BIN: the module Rk86_rom_data on stdout, from Emu80's two files. Anything but
   the expected bytes fails, and the build with it. *)

let monitor_file_sha1 = "50c70fe53a10df7fe176056d8d874dbbafb9e9ed"
let monitor_sha1 = "8f3d472203e550e9854dd79e1f44628635581ed0"
let font_sha1 = "8652787603bee9b4da204745e3b2aa07a4783dfc"

(* Emu80 changed this byte (address F890) for RK-DOS: PROVENANCE.md *)
let patched = 0x90

let fail fmt =
  Printf.ksprintf
    (fun message ->
      prerr_endline ("gen_roms: " ^ message);
      exit 1)
    fmt

let check what ~sha1 s =
  let actual = Rk86_sha1.hex s in
  if actual <> sha1 then fail "%s: SHA-1 %s, expected %s" what actual sha1

let read path ~size =
  let s = In_channel.with_open_bin path In_channel.input_all in
  if String.length s <> size then
    fail "%s: %d bytes, expected %d" (Filename.basename path) (String.length s) size;
  s

let monitor path =
  let file = Filename.basename path in
  let s = read path ~size:2048 in
  if s.[patched] <> '\xe0' then fail "%s: byte %04x is not E0" file patched;
  check file ~sha1:monitor_file_sha1 s;
  let restored = String.mapi (fun i c -> if i = patched then '\xf0' else c) s in
  check (file ^ " restored") ~sha1:monitor_sha1 restored;
  restored

let font path =
  let s = read path ~size:1024 in
  check (Filename.basename path) ~sha1:font_sha1 s;
  s

let emit name s =
  Printf.printf "let %s = \"" name;
  String.iter (fun c -> Printf.printf "\\x%02x" (Char.code c)) s;
  print_endline "\""

let () =
  match Sys.argv with
  | [| _; monitor_path; font_path |] ->
      let monitor = monitor monitor_path and font = font font_path in
      emit "monitor" monitor;
      emit "font" font;
      Printf.printf "let monitor_sha1 = %S\n" monitor_sha1;
      Printf.printf "let font_sha1 = %S\n" font_sha1
  | _ -> fail "usage: gen_roms RK86.ROM SGR.BIN"
