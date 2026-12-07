(* Tape parsing on synthetic tapes, then on the game tapes of the emu80v4 submodule, read at run
   time: only verdicts and hashes are printed. *)
open Rk86

let%expect_test "sha256" =
  List.iter
    (fun s -> print_endline (I8080_trace.Sha256.hex s))
    [ ""; "abc"; "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq" ];
  [%expect
    {|
    e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855
    ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad
    248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1
    |}]

let%expect_test "checksum" =
  let bytes l = String.init (List.length l) (fun i -> Char.chr (List.nth l i)) in
  List.iter
    (fun l -> Printf.printf "%04X " (Tape.checksum (bytes l)))
    [
      [];
      [ 0 ];
      [ 0xff ];
      [ 0xc3; 0x36; 0xf8 ];
      [ 0; 0 ];
      [ 0xff; 0xff ];
      [ 1; 2 ];
      [ 0x80; 0x80; 1 ];
      [ 1; 1; 1; 1 ];
    ];
  List.iter (fun b -> Printf.printf "%04X " (Tape.checksum (String.make 256 b))) [ '\000'; '\255' ];
  print_newline ();
  [%expect {| 0000 0000 00FF F9F1 0000 FFFE 0103 0101 0304 0000 FF00 |}]

let be16 n = String.init 2 (fun i -> Char.chr ((n lsr (8 * (1 - i))) land 0xff))
let trailer payload = "\x00\xe6" ^ be16 (Tape.checksum payload)

let tape ?(e6 = false) ?(sum = true) ?(after = "") ~start ~end_ payload =
  (if e6 then "\xe6" else "")
  ^ be16 start ^ be16 end_ ^ payload
  ^ (if sum then trailer payload else "")
  ^ after

let show ?lenient tape =
  match Tape.parse ?lenient tape with
  | Error e -> Printf.printf "error: %s\n" e
  | Ok t ->
      Printf.printf "%04X-%04X %d bytes%s%s\n" t.start t.end_ (String.length t.payload)
        (match t.trailer with Verified c -> Printf.sprintf ", checksum %04X" c | Absent -> "")
        (String.concat "" (List.map (fun w -> "\n  warning: " ^ w) t.warnings))

let payload n = String.init n (fun i -> Char.chr (i * 7 land 0xff))

let%expect_test "accepted forms" =
  show (tape ~start:0 ~end_:0x1f (payload 0x20));
  show (tape ~e6:true ~start:0x100 ~end_:0x1ff (payload 0x100));
  show (tape ~start:0x10 ~end_:0x10 (payload 1));
  show
    (tape ~sum:false
       ~after:("\x00\x00\x00\xe6" ^ be16 (Tape.checksum (payload 0x20)))
       ~start:0 ~end_:0x1f (payload 0x20));
  show (tape ~start:0 ~end_:0x7fff (payload 0x8000));
  show (tape ~sum:false ~start:0 ~end_:0xf (payload 0x10));
  [%expect
    {|
    0000-001F 32 bytes, checksum C390
    0100-01FF 256 bytes, checksum 0580
    0010-0010 1 bytes, checksum 0000
    0000-001F 32 bytes, checksum C390
    0000-7FFF 32768 bytes, checksum C600
      warning: 7600-7FFF reaches the monitor's work area and video RAM
    0000-000F 16 bytes
      warning: no trailer: the checksum is not checked
    |}]

let%expect_test "rejected forms" =
  let ok = tape ~start:0x20 ~end_:0x2f (payload 0x10) in
  show "";
  show "\xe6";
  show "\x00\x00\x00";
  show "\xe6\x00\x00\x00";
  show (tape ~start:0x30 ~end_:0x20 (payload 0x10));
  show (tape ~start:0x7ff0 ~end_:0x8000 (payload 0x11));
  show (tape ~start:0x8000 ~end_:0x8000 (payload 1));
  show (tape ~sum:false ~start:0 ~end_:0xf (String.sub (payload 0x10) 0 9));
  show (tape ~sum:false ~start:0 ~end_:0xf "");
  show (ok ^ "\x00");
  show (ok ^ "\x00\xe6\x12");
  show (ok ^ "\x00\xe6\x12\x34\x56");
  show (tape ~sum:false ~after:"\x00\x00\xe6\x12\x34" ~start:0x20 ~end_:0x2f (payload 0x10));
  show (tape ~sum:false ~start:0x20 ~end_:0x2f (payload 0x10) ^ "\x01\xe6\x12\x34");
  [%expect
    {|
    error: truncated header
    error: truncated header
    error: truncated header
    error: truncated header
    error: start 0030 is after end 0020
    error: range 7FF0-8000 is not in RAM (0000-7FFF)
    error: range 8000-8000 is not in RAM (0000-7FFF)
    error: truncated payload: 9 of 16 bytes
    error: truncated payload: 0 of 16 bytes
    error: 1 trailing bytes
    error: 3 trailing bytes
    error: 5 trailing bytes
    error: checksum E148, the trailer says 1234
    error: 4 trailing bytes
    |}]

let%expect_test "wrong checksum, lenient trailing bytes" =
  let p = payload 0x10 in
  let bad = be16 0x20 ^ be16 0x2f ^ p ^ "\x00\xe6\x12\x34" in
  show bad;
  show ~lenient:true bad;
  let ok = tape ~start:0x20 ~end_:0x2f p in
  show ~lenient:true (ok ^ "\x01\x02");
  show ~lenient:true (tape ~sum:false ~after:"\x01\x02\x03" ~start:0x20 ~end_:0x2f p);
  show ~lenient:true (tape ~start:0x75f0 ~end_:0x75ff p);
  show ~lenient:true (tape ~start:0x75f0 ~end_:0x7600 (payload 0x11));
  show ~lenient:true (tape ~start:0x7700 ~end_:0x7710 (payload 0x11));
  [%expect
    {|
    error: checksum E148, the trailer says 1234
    error: checksum E148, the trailer says 1234
    0020-002F 16 bytes, checksum E148
      warning: 2 trailing bytes ignored
    0020-002F 16 bytes
      warning: no trailer, and 3 trailing bytes ignored
    75F0-75FF 16 bytes, checksum E148
    75F0-7600 17 bytes, checksum 4BB8
      warning: 7600-7600 reaches the monitor's work area and video RAM
    7700-7710 17 bytes, checksum 4BB8
      warning: 7700-7710 reaches the monitor's work area and video RAM
    |}]

let games = "../../../thirdparty/emu80v4/dist/rk86/sdcard/GAMES/"
let read path = In_channel.with_open_bin path In_channel.input_all
let provenance = lazy (read "../../../PROVENANCE.md")

let contains s sub =
  let n = String.length sub in
  let rec at i = i + n <= String.length s && (String.sub s i n = sub || at (i + 1)) in
  at 0

(* the line of PROVENANCE.md that names the file *)
let line name =
  List.find_opt
    (fun l -> contains l (Printf.sprintf "`GAMES/%s`" name))
    (String.split_on_char '\n' (Lazy.force provenance))

let describe name =
  let tape = read (games ^ name) in
  let recorded =
    match line name with Some l -> contains l (I8080_trace.Sha256.hex tape) | None -> false
  in
  let outcome ?lenient () =
    match Tape.parse ?lenient tape with
    | Error e -> e
    | Ok t ->
        Printf.sprintf "%04X-%04X, %s" t.start t.end_
          (match t.trailer with
          | Verified c -> Printf.sprintf "checksum %04X" c
          | Absent -> Printf.sprintf "no trailer, payload checksum %04X" (Tape.checksum t.payload))
  in
  Printf.sprintf "%s: sha256 recorded %b; strict: %s; lenient: %s" name recorded (outcome ())
    (outcome ~lenient:true ())

let names = [ "TETRIS1"; "XONIX"; "XONIX-S"; "TETR2"; "TETRIS4"; "XONIX1"; "KLAD"; "PITON" ]

let want =
  [
    "TETRIS1.RK: sha256 recorded true; strict: 0000-04FF, checksum 5CC1; lenient: 0000-04FF, \
     checksum 5CC1";
    "XONIX.RK: sha256 recorded true; strict: 0000-07C2, checksum 6D16; lenient: 0000-07C2, \
     checksum 6D16";
    "XONIX-S.RK: sha256 recorded true; strict: 0000-07FF, checksum 6493; lenient: 0000-07FF, \
     checksum 6493";
    "TETR2.RK: sha256 recorded true; strict: 33 trailing bytes; lenient: 0000-0C61, checksum D482";
    "TETRIS4.RK: sha256 recorded true; strict: 3 trailing bytes; lenient: 3000-365F, checksum DB92";
    "XONIX1.RK: sha256 recorded true; strict: 3 trailing bytes; lenient: 0000-0AFF, checksum DC0A";
    "KLAD.RK: sha256 recorded true; strict: 0000-334F, checksum 8AA2; lenient: 0000-334F, checksum \
     8AA2";
    "PITON.RK: sha256 recorded true; strict: 1100-1288, checksum 42C5; lenient: 1100-1288, \
     checksum 42C5";
  ]

(* silent when the files are there and right; the submodule being absent is reported, not failed *)
let%expect_test "game tapes" =
  let files = List.map (fun n -> n ^ ".RK") names in
  if not (List.for_all (fun f -> Sys.file_exists (games ^ f)) files) then
    prerr_endline "skipped: the emu80v4 game tapes are absent"
  else begin
    let got = List.map describe files in
    if got <> want then List.iter print_endline got
  end;
  [%expect {||}]
