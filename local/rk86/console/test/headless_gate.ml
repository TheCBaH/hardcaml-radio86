(* The screen gate through the rk86_console binary: a case's keys typed by --type, the screen it prints a hash
   of, and the reference's grid hashed the same way. Only verdicts are printed. *)
module Raster = Rk86_observe.Raster

let fail fmt =
  Printf.ksprintf
    (fun s ->
      prerr_endline s;
      exit 1)
    fmt

let text_of_keys (keys : Rk86.Case.key list) =
  String.concat ""
    (List.map
       (fun (k : Rk86.Case.key) ->
         match (k.name, String.length k.name) with
         | "enter", _ -> "\n"
         | "space", _ -> " "
         | n, 1 -> n
         | n, _ -> fail "no text for the key %s" n)
       keys)

let reference_hash (grid : int array) =
  let columns = Rk86.Grid.columns and rows = Rk86.Grid.rows in
  let row r =
    Raster.line
      (Array.init columns (fun c ->
           let v = grid.((r * columns) + c) in
           if v < 0 then None else Some v))
  in
  I8080_trace.Sha256.hex (String.concat "\n" (List.init rows row))

let () =
  match Sys.argv with
  | [| _; binary; file; clocks |] ->
      let name = Filename.remove_extension (Filename.basename file) in
      let case =
        match Rk86.Case.parse (In_channel.with_open_text file In_channel.input_all) with
        | Ok c -> c
        | Error e -> fail "%s" e
      in
      let expected = reference_hash (Rk86.Capture.run case).selected in
      let image = "image.bin" in
      Out_channel.with_open_bin image (fun oc -> output_string oc (Rk86.Case.image case));
      let args =
        [ binary; "--headless"; "--clocks"; clocks; "--image"; image ]
        @ match case.keys with [] -> [] | keys -> [ "--type"; text_of_keys keys ]
      in
      let ic = Unix.open_process_args_in binary (Array.of_list args) in
      let out = In_channel.input_all ic in
      (match Unix.close_process_in ic with
      | WEXITED 0 -> ()
      | _ -> fail "%s: the console failed" name);
      let got =
        match String.split_on_char ' ' (String.trim out) |> List.rev with h :: _ -> h | [] -> ""
      in
      if got <> expected then fail "%s: the headless screen is not the reference's" name;
      Printf.printf "%s: the headless screen equals the reference's\n" name
  | _ -> fail "usage: headless_gate <rk86_console> <case> <clocks>"
