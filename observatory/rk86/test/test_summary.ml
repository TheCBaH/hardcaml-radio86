module S = Rk86_summary

let boot =
  {
    S.case = "boot";
    counts = [ ("frames", 2); ("fetches", 1_000_000_000_000_000) ];
    matched = true;
    ranges = [ { first = 0; last = 30207 }; { first = 30416; last = 32755 } ];
  }

let%expect_test "summary_writer" =
  let out = Filename.temp_dir "rk86" "summary" in
  let file = List.fold_left Filename.concat out [ "rk86"; "summary"; "boot.json" ] in
  let write t =
    match S.write ~out t with
    | Ok () -> print_endline "written"
    | Error e -> print_endline ("refused: " ^ e)
  in
  let many = List.init 17 (fun i -> ("c" ^ string_of_int i, i)) in
  write { boot with case = "Boot reached" };
  write { boot with case = "c" ^ String.make 40 'x' };
  write { boot with ranges = [ { first = 2; last = 1 } ] };
  write { boot with ranges = [ { first = 0; last = 0x10000 } ] };
  write { boot with ranges = List.init 17 (fun i -> { S.first = i; last = i }) };
  write { boot with counts = [ ("n", -1) ] };
  write { boot with counts = [ ("n", 1_000_000_000_000_001) ] };
  write { boot with counts = [ ("n", 1); ("n", 2) ] };
  write { boot with counts = many };
  Printf.printf "exists: %b\n" (Sys.file_exists file);
  write boot;
  let text = In_channel.with_open_bin file In_channel.input_all in
  print_string text;
  let read = Option.get (S.of_string text) in
  Printf.printf "read back: %b\n" (S.to_string read = Ok text);
  Sys.remove file;
  List.iter Sys.rmdir [ Filename.dirname file; Filename.concat out "rk86"; out ];
  [%expect
    {|
    refused: the case is not a name
    refused: the case is not a name
    refused: not at most 16 address ranges
    refused: not at most 16 address ranges
    refused: not at most 16 address ranges
    refused: not at most 16 named counts
    refused: not at most 16 named counts
    refused: not at most 16 named counts
    refused: not at most 16 named counts
    exists: false
    written
    {"case":"boot","counts":{"fetches":1000000000000000,"frames":2},"match":true,"ranges":[{"first":0,"last":30207},{"first":30416,"last":32755}]}
    read back: true
    |}]
