(* rk86_fixture_vcd FILE: a waveform of the S1p fixture, for the commands *)
module F = Rk86_fixture

let () =
  let vcd =
    F.vcd (F.reset @ F.fetch ~pc:0 0x77 @ F.write ~pc:1 ~addr:0x2000 0x2a @ F.fetch ~pc:1 0x00)
  in
  Out_channel.with_open_bin Sys.argv.(1) (fun oc ->
      output_string oc (In_channel.with_open_bin vcd In_channel.input_all));
  Sys.remove vcd
