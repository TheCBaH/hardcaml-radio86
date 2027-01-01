let ram_member = Rk86.Ram.name
let rom_members = (Rk86.Rom.monitor_name, Rk86.Rom.font_name)
let stub = Stub_source.text

let command =
  "verilator --cc --top-module rk86_top -O3 -Wno-fatal -Wno-COMBDLY -Wno-CMPCONST -Wno-UNSIGNED \
   --Mdir obj rk86_top.v rk86_samples_stub.cpp"

(* the simulation build with an idle bench, the RAM readable from C++, and the ROMs of a loadable one *)
let verilog ?(roms = Rk86.Top.Constant) () =
  let circuit = Rk86.Top.circuit_loaded ~roms () in
  let readable =
    match roms with
    | Constant -> [ ram_member ]
    | Loadable -> [ ram_member; fst rom_members; snd rom_members ]
  in
  Hardcaml.Signal_graph.filter (Hardcaml.Circuit.signal_graph circuit) ~f:(fun s ->
      (not (Hardcaml.Signal.is_empty s))
      && List.exists (fun name -> List.mem name (Hardcaml.Signal.names s)) readable)
  |> List.iter (fun s -> ignore (Hardcaml.Signal.set_comment s "verilator public_flat_rd"));
  (* the stub moves the enable dividers on when it passes over clocks *)
  Hardcaml.Signal_graph.filter (Hardcaml.Circuit.signal_graph circuit) ~f:(fun s ->
      (not (Hardcaml.Signal.is_empty s))
      && List.exists (fun name -> List.mem name [ "div9"; "div12" ]) (Hardcaml.Signal.names s))
  |> List.iter (fun s -> ignore (Hardcaml.Signal.set_comment s "verilator public_flat_rw"));
  let b = Buffer.create (1 lsl 20) in
  Hardcaml.Rtl.output ~output_mode:(To_buffer b) Verilog circuit;
  Buffer.contents b

(* the SHA-1 that a loadable build checks the ROMs it is given against: no bytes *)
let digests_header () =
  let open Rk86_spec.Rom_digests in
  Printf.sprintf
    "static const char rk86_monitor_file_sha1[] = %S;\n\
     static const char rk86_monitor_sha1[] = %S;\n\
     static const char rk86_font_sha1[] = %S;\n"
    monitor_file_sha1 monitor_sha1 font_sha1

(* the monitor as a C array, from the ROM the build was given: nothing but its checked bytes *)
let constant_header () =
  let rom = Rk86.Roms.monitor in
  if Rk86_spec.Sha1.hex rom <> Rk86.Roms.monitor_sha1 then
    failwith "Rk86_model: the monitor's SHA-1";
  let b = Buffer.create 16384 in
  Buffer.add_string b "static const unsigned char rk86_rom_bytes[] = {";
  String.iteri
    (fun i c ->
      Buffer.add_string b
        (Printf.sprintf "%s0x%02x," (if i mod 16 = 0 then "\n" else "") (Char.code c)))
    rom;
  Buffer.add_string b "\n};\n";
  Buffer.contents b

let rom_header ?(roms = Rk86.Top.Constant) () =
  match roms with Constant -> constant_header () | Loadable -> digests_header ()

let write file text = Out_channel.with_open_bin file (fun oc -> output_string oc text)

let generate ?roms ~dir ~verilog () =
  write (Filename.concat dir "rk86_top.v") verilog;
  write (Filename.concat dir "rk86_samples_stub.cpp") stub;
  write (Filename.concat dir "rk86_rom.h") (rom_header ?roms ());
  if Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote dir) command) <> 0 then
    failwith ("command failed: " ^ command)
