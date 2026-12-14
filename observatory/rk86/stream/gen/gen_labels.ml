(* gen_labels MONITOR.SYM: the module Labels_data on stdout. A line is a name and four hex digits. *)

let () =
  let path = Sys.argv.(1) in
  let name_char = function 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> true | _ -> false in
  let hex_char = function '0' .. '9' | 'A' .. 'F' | 'a' .. 'f' -> true | _ -> false in
  print_endline "let all = [";
  In_channel.with_open_text path In_channel.input_lines
  |> List.iteri (fun i line ->
      match String.split_on_char ' ' (String.trim line) |> List.filter (( <> ) "") with
      | [] -> ()
      | [ name; value ]
        when String.for_all name_char name
             && String.length value = 4
             && String.for_all hex_char value ->
          Printf.printf "  (%S, 0x%s);\n" name value
      | _ ->
          Printf.eprintf "gen_labels: %s:%d: not a name and a value\n" (Filename.basename path)
            (i + 1);
          exit 1);
  print_endline "]"
