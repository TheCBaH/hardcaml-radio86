(* usage: rk86_summary_check <directory> <file>...
   Writes each file that is a summary, as parsed, under its name into the directory. The first that is
   not fails the run, naming only the file: this goes to the CI log. *)

let () =
  match Array.to_list Sys.argv with
  | _ :: dir :: files ->
      List.iter
        (fun file ->
          let name = Filename.basename file in
          let summary =
            Rk86_summary.of_string (In_channel.with_open_bin file In_channel.input_all)
          in
          match Option.map Rk86_summary.to_string summary with
          | Some (Ok line) ->
              Out_channel.with_open_bin (Filename.concat dir name) (fun oc -> output_string oc line)
          | _ ->
              Printf.eprintf "summary-check: %s: not a summary\n" name;
              exit 1)
        files
  | _ ->
      prerr_endline "usage: rk86_summary_check <directory> <file>...";
      exit 2
