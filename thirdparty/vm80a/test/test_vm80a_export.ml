(* An export of an FST: the waveform of the MVI/STA/HLT fixture on vm80a_sim, committed. *)
open I8080_trace

let ( // ) = Filename.concat
let read f = In_channel.with_open_bin f In_channel.input_all
let load file = match Manifest.load file with Ok m -> m | Error e -> failwith e
let fst = "../golden/mvi-sta-hlt.fst"

let%expect_test "export_fst_roundtrip" =
  let m = load "../manifest.json" in
  let events =
    match Observe.run m (Hwfrp_native.open_file fst) with
    | Ok r -> r.events
    | Error l -> failwith (String.concat "\n" l)
  in
  let dir = Filename.temp_dir "vm80a" ".export" in
  (match Export.write ~dir m ~trace:fst events with Ok () -> () | Error e -> failwith e);
  let m = load (dir // "manifest.json") in
  let t = Option.get m.trace in
  Printf.printf "version %d, trace %s, format %s\n" (Option.get m.export_version) t.file t.format;
  Printf.printf "trace copied: %b, events equal the golden ones: %b\n"
    (read (dir // t.file) = read fst)
    (read (dir // "events.jsonl") = read "../golden/mvi-sta-hlt.jsonl");
  (match Export.replay ~dir with
  | Ok { differs = []; legacy } -> Printf.printf "replay: byte exact, legacy %b\n" legacy
  | Ok { differs; _ } -> Printf.printf "replay differs: %s\n" (String.concat ", " differs)
  | Error e -> print_endline e);
  [%expect
    {|
    version 2, trace trace.fst, format fst
    trace copied: true, events equal the golden ones: true
    replay: byte exact, legacy false
    |}]
