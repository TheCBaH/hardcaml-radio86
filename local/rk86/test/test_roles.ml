(* The sample stream's roles are a plain table: it agrees with the profile's record, with the list the
   batched engine's stub is built from, and with what a header of each tier reads back. *)
module Roles = Rk86_observe.Roles
module Samples = Rk86_observe.Samples

let full = Samples.roles Samples.Full

let profile =
  List.tl (Roles.to_list (Roles.map2 Roles.port_names Roles.port_widths ~f:(fun n w -> (n, w))))

(* the X(role, port, width) entries of the stub's RK86_ROLES *)
let stub =
  let source =
    In_channel.with_open_text "../../verilog/rk86_samples_stub.cpp" In_channel.input_all
  in
  let rec definition = function
    | l :: rest when String.starts_with ~prefix:"#define RK86_ROLES(X)" l ->
        let rec continued = function
          | l :: rest when String.ends_with ~suffix:"\\" l -> l :: continued rest
          | l :: _ -> [ l ]
          | [] -> []
        in
        continued rest
    | _ :: rest -> definition rest
    | [] -> []
  in
  String.split_on_char 'X' (String.concat " " (definition (String.split_on_char '\n' source)))
  |> List.filter_map (fun entry ->
      if not (String.starts_with ~prefix:"(" entry) then None
      else
        Scanf.sscanf entry "(%[a-z0-9_], %[a-z0-9_], %d)" (fun role _ width -> Some (role, width)))

let%expect_test "roles" =
  Printf.printf "%d roles: the profile's %b, the stub's %b\n" (List.length full) (full = profile)
    (full = stub);
  List.iter
    (fun tier ->
      let header = Samples.header ~tier ~watch:[] in
      let read = Samples.Reader.header (Samples.Writer.header (Samples.Writer.create header)) in
      Printf.printf "%d in a header, in the profile's order %b, read back %b\n"
        (List.length header.roles)
        (header.roles = List.filter (fun r -> List.mem r header.roles) profile)
        (Result.map fst read = Ok header))
    [ Samples.Full; Samples.Console ];
  [%expect
    {|
    58 roles: the profile's true, the stub's true
    58 in a header, in the profile's order true, read back true
    25 in a header, in the profile's order true, read back true
    |}]
