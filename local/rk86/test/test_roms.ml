(* The generated ROMs. Only hashes, lengths and verdicts are printed, never bytes. *)

let%expect_test "sha1" =
  List.iter
    (fun s -> print_endline (Rk86_spec.Sha1.hex s))
    [
      ""; "abc"; "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"; String.make 1000000 'a';
    ];
  [%expect
    {|
    da39a3ee5e6b4b0d3255bfef95601890afd80709
    a9993e364706816aba3e25717850c26c9cd0d89d
    84983e441c3bd26ebaae4aa1f95129e5e54670f1
    34aa973cd4c4daa4f61eeb2bdbad27316534016f
    |}]

let%expect_test "roms_hashes" =
  List.iter
    (fun (name, rom, declared) ->
      let sha1 = Rk86_spec.Sha1.hex rom in
      Printf.printf "%s: %d bytes, SHA-1 %s, declared %b\n" name (String.length rom) sha1
        (declared = sha1))
    Rk86.Roms.[ ("monitor", monitor, monitor_sha1); ("font", font, font_sha1) ];
  [%expect
    {|
    monitor: 2048 bytes, SHA-1 8f3d472203e550e9854dd79e1f44628635581ed0, declared true
    font: 1024 bytes, SHA-1 8652787603bee9b4da204745e3b2aa07a4783dfc, declared true
    |}]

let source file = "../../../thirdparty/emu80v4/dist/rk86/" ^ file
let read path = In_channel.with_open_bin path In_channel.input_all

(* gen_roms on temporary copies of the two files, byte [at] of [file] replaced by [f] of it *)
let generate ?change () =
  let dir = Filename.temp_dir "rk86" "" in
  let path name = Filename.concat dir name in
  let copy name =
    let s = read (source name) in
    let s =
      match change with
      | Some (file, at, f) when file = name -> String.mapi (fun i c -> if i = at then f c else c) s
      | _ -> s
    in
    Out_channel.with_open_bin (path name) (fun oc -> output_string oc s);
    path name
  in
  let monitor = copy "rk86.rom" and font = copy "sgr.bin" in
  let rc =
    Sys.command
      (Filename.quote_command "../gen/gen_roms.exe" ~stdout:(path "out") ~stderr:(path "err")
         [ monitor; font ])
  in
  Printf.printf "rc %d, module %b\n%s" rc (read (path "out") <> "") (read (path "err"));
  List.iter (fun name -> Sys.remove (path name)) [ "rk86.rom"; "sgr.bin"; "out"; "err" ];
  Sys.rmdir dir

let flip c = Char.chr (Char.code c lxor 1)

let%expect_test "roms_patch_guard" =
  generate ();
  (* the byte already restored, as in the original monitor *)
  generate ~change:("rk86.rom", 0x90, fun _ -> '\xf0') ();
  generate ~change:("rk86.rom", 0, flip) ();
  generate ~change:("sgr.bin", 0, flip) ();
  [%expect
    {|
    rc 0, module true
    rc 1, module false
    gen_roms: rk86.rom: byte 0090 is not E0
    rc 1, module false
    gen_roms: rk86.rom: SHA-1 252bd078b0f12ad17526a5a4a8f0c05e4d0683ff, expected 50c70fe53a10df7fe176056d8d874dbbafb9e9ed
    rc 1, module false
    gen_roms: sgr.bin: SHA-1 63c27903bf5a94505c246c9820b5aab1c3be42b2, expected 8652787603bee9b4da204745e3b2aa07a4783dfc
    |}]
