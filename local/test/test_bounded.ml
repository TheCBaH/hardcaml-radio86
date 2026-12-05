(* A long trace, written by the harness to disk, then exported and replayed by the real command in
   processes of their own: neither may need memory in proportion to the trace. *)
open I8080_rtl

let ( // ) = Filename.concat
let observe = "../../observatory/bin/i8080_observe.exe"
let bound_mib = 96

let rec remove path =
  if Sys.is_directory path then begin
    Array.iter (fun f -> remove (path // f)) (Sys.readdir path);
    Sys.rmdir path
  end
  else Sys.remove path

(* the exit status and whether the peak resident set stayed under the bound *)
let child ~log name args =
  let status = Sys.command (Filename.quote_command observe args ~stdout:log ~stderr:log) in
  let lines = In_channel.with_open_text log In_channel.input_lines in
  let peak =
    List.find_map (fun l -> try Scanf.sscanf l "peak rss %d kB" Option.some with _ -> None) lines
  in
  let within = match peak with Some kb -> kb < bound_mib * 1024 | None -> false in
  Printf.printf "%s: exit %d, within the bound %b\n" name status within;
  if status <> 0 || not within then List.iter print_endline lines

let%expect_test "bounded_export_replay" =
  let dir = Filename.temp_dir "bounded" "" in
  Fun.protect
    ~finally:(fun () -> remove dir)
    (fun () ->
      let vcd = dir // "nop-jmp.vcd" and out = dir // "export" and log = dir // "log" in
      let memory = Harness.new_memory () in
      (* NOP; JMP 0000 *)
      Harness.load_program memory ~origin:0 "\x00\xc3\x00\x00";
      let stim = match Stimulus.parse "reset 0 @4\n" with Ok s -> s | Error e -> failwith e in
      Out_channel.with_open_bin vcd (fun oc ->
          ignore
            (Harness.run ~max_tstates:2_000_000 ~record:false ~history:false ~vcd:oc ~stim ~memory
               ()));
      let size = In_channel.with_open_bin vcd In_channel.length in
      Printf.printf "trace %Ld MiB, peak resident set bound %d MiB\n" (Int64.div size 1048576L)
        bound_mib;
      child ~log "observe --export"
        [
          "observe";
          "--manifest";
          "../manifest.json";
          "--trace";
          vcd;
          "--export";
          out;
          "--report-rss";
        ];
      (* replay reads the copy in the export *)
      Sys.remove vcd;
      child ~log "replay" [ "replay"; out; "--report-rss" ]);
  [%expect
    {|
    trace 130 MiB, peak resident set bound 96 MiB
    observe --export: exit 0, within the bound true
    replay: exit 0, within the bound true
    |}]
