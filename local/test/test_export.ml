(* Export directories: the trace under the name of its format, replayed byte for byte, and the
   exports made before they had a version. *)
open I8080_trace

let ( // ) = Filename.concat
let read f = In_channel.with_open_bin f In_channel.input_all
let write f s = Out_channel.with_open_bin f (fun oc -> Out_channel.output_string oc s)
let load file = match Manifest.load file with Ok m -> m | Error e -> failwith e

let events m file =
  match Observe.run m (Hwfrp_native.open_file file) with
  | Ok r -> r.events
  | Error l -> failwith (String.concat "\n" l)

let export m ~trace =
  let dir = Filename.temp_dir "i8080" ".export" in
  (match Export.write ~dir m ~trace (events m trace) with Ok () -> () | Error e -> failwith e);
  dir

let replay dir =
  match Export.replay ~dir with
  | Ok { differs = []; legacy } -> Printf.printf "replay: byte exact, legacy %b\n" legacy
  | Ok { differs; _ } -> Printf.printf "replay differs: %s\n" (String.concat ", " differs)
  | Error e -> Printf.printf "replay: %s\n" e

let describe dir =
  let m = load (dir // "manifest.json") in
  let t = Option.get m.trace in
  Printf.printf "version %s, trace %s, format %s\n"
    (match m.export_version with Some v -> string_of_int v | None -> "none")
    t.file t.format;
  print_endline (String.concat " " (List.sort compare (Array.to_list (Sys.readdir dir))))

let%expect_test "export_vcd_roundtrip" =
  let m = load "../manifest.json" in
  let vcd = Filename.temp_file "i8080" ".vcd" in
  let oc = open_out_bin vcd in
  ignore (Fixture.run ~vcd:oc Fixture.wait2);
  close_out oc;
  let dir = export m ~trace:vcd in
  describe dir;
  let t = Option.get (load (dir // "manifest.json")).trace in
  Printf.printf "trace copied: %b, size and hash recorded: %b\n"
    (read (dir // t.file) = read vcd)
    (t.bytes = String.length (read vcd) && t.sha256 = Sha256.hex (read vcd));
  replay dir;
  (* exporting the trace a directory already holds does not lose it *)
  ignore (export m ~trace:vcd);
  (match Export.write ~dir m ~trace:(dir // t.file) (events m vcd) with
  | Ok () -> replay dir
  | Error e -> print_endline e);
  write (dir // "events.txt") (read (dir // "events.txt") ^ "more\n");
  replay dir;
  [%expect
    {|
    version 2, trace trace.vcd, format vcd
    events.jsonl events.txt manifest.json perfetto.json trace.vcd
    trace copied: true, size and hash recorded: true
    replay: byte exact, legacy false
    replay: byte exact, legacy false
    replay differs: events.txt
    |}]

(* written by the exporter before it had versions, from the MVI/STA/HLT fixture's waveform *)
let legacy = "fixtures/legacy.export"

let%expect_test "replay_legacy_bundle" =
  describe legacy;
  replay legacy;
  (* the same mismatch in an export of this version *)
  let dir = export (load (legacy // "manifest.json")) ~trace:(legacy // "trace.fst") in
  let m = load (dir // "manifest.json") in
  Sys.rename (dir // "trace.vcd") (dir // "trace.fst");
  let t = { (Option.get m.trace) with file = "trace.fst"; format = "fst" } in
  write (dir // "manifest.json") (Manifest.to_string { m with trace = Some t });
  describe dir;
  replay dir;
  [%expect
    {|
    version none, trace trace.fst, format fst
    events.jsonl events.txt manifest.json perfetto.json trace.fst
    replay: byte exact, legacy true
    version 2, trace trace.fst, format fst
    events.jsonl events.txt manifest.json perfetto.json trace.fst
    replay: trace.fst: the content is vcd, the manifest records fst
    |}]
