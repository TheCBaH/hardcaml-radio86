module Tar = Rk86_web_core.Tar

let files =
  [
    ("session.log", "one\n");
    ("images/aa.bin", String.init 513 (fun i -> Char.chr (i land 0xff)));
    ("empty", "");
  ]

let%expect_test "round_trip" =
  let archive = Tar.write files in
  Printf.printf "%d bytes\n" (String.length archive);
  Printf.printf "%b\n" (Tar.read archive = Ok files);
  [%expect {|
    4096 bytes
    true
    |}]

let%expect_test "any_files_round_trip" =
  let gen =
    let name = QCheck.string_size ~gen:(QCheck.Gen.char_range 'a' 'z') QCheck.Gen.(1 -- 100) in
    QCheck.(list_size Gen.(0 -- 5) (pair name (string_size Gen.(0 -- 2000))))
  in
  QCheck.Test.check_exn ~rand:(Random.State.make [| 86 |])
    (QCheck.Test.make ~name:"tar" ~count:200 gen (fun files ->
         Tar.read (Tar.write files) = Ok files))

let%expect_test "damaged_archives" =
  let archive = Tar.write [ ("a", "x") ] in
  let with_byte at c =
    let b = Bytes.of_string archive in
    Bytes.set b at c;
    Bytes.to_string b
  in
  let show a =
    match Tar.read a with
    | Ok l -> Printf.printf "%d files\n" (List.length l)
    | Error m -> print_endline m
  in
  show "";
  show (String.sub archive 0 1024);
  show (String.sub archive 0 512);
  show (with_byte 0 'b');
  show (with_byte 124 '7');
  show (String.make 1024 '\000');
  [%expect
    {|
    truncated archive
    truncated archive
    truncated archive
    no ustar header at byte 0
    no ustar header at byte 0
    0 files
    |}];
  (match Tar.write [ (String.make 101 'n', "") ] with
  | _ -> print_endline "written"
  | exception Invalid_argument _ -> print_endline "refused");
  [%expect {| refused |}]

let%expect_test "tar_reads_it" =
  let path = Filename.temp_file "rk86" ".tar" in
  Out_channel.with_open_bin path (fun oc -> output_string oc (Tar.write files));
  ignore (Sys.command ("tar -tf " ^ Filename.quote path));
  Sys.remove path;
  [%expect {|
    session.log
    images/aa.bin
    empty
    |}]
