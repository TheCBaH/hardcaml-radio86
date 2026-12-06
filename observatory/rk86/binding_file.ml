module M = I8080_trace.Manifest
module Names = Map.Make (String)

type t = { binding : Profile.binding; trace : M.trace_ref option }

let format = "rk86-manifest/1"

type role = { path : string list; width : int }

type file = {
  profile : string;
  name : string;
  description : string;
  rule : M.rule;
  roles : role Names.t;
  trace_ref : M.trace_ref option;
}

let role_c =
  Jsont.Object.map ~kind:"role" (fun path width -> { path; width })
  |> Jsont.Object.mem "path" Jsont.(list string) ~enc:(fun r -> r.path)
  |> Jsont.Object.mem "width" Jsont.int ~enc:(fun r -> r.width)
  |> Jsont.Object.finish

let roles_c = Jsont.Object.as_string_map role_c

let file_c =
  Jsont.Object.map ~kind:"rk86 manifest" (fun () profile name description rule roles trace_ref ->
      { profile; name; description; rule; roles; trace_ref })
  |> Jsont.Object.mem "format" (Jsont.enum ~kind:"format" [ (format, ()) ]) ~enc:(fun _ -> ())
  |> Jsont.Object.mem "profile" Jsont.string ~enc:(fun f -> f.profile)
  |> Jsont.Object.mem "name" Jsont.string ~enc:(fun f -> f.name)
  |> Jsont.Object.mem "description" Jsont.string ~dec_absent:"" ~enc:(fun f -> f.description)
  |> Jsont.Object.mem "rule" M.rule_jsont ~enc:(fun f -> f.rule)
  |> Jsont.Object.mem "roles" roles_c ~enc:(fun f -> f.roles)
  |> Jsont.Object.opt_mem "trace" M.trace_ref_jsont ~enc:(fun f -> f.trace_ref)
  |> Jsont.Object.finish

let to_string { binding = b; trace } =
  let roles =
    List.fold_left
      (fun m (p : I8080_trace.Discover.probe) ->
        Names.add p.name { path = p.path; width = p.width } m)
      Names.empty (Profile.probes b)
  in
  let f =
    {
      profile = Profile.id;
      name = b.name;
      description = b.description;
      rule = b.rule;
      roles;
      trace_ref = trace;
    }
  in
  match Jsont_bytesrw.encode_string ~format:Jsont.Indent file_c f with
  | Ok s -> s ^ "\n"
  | Error e -> failwith e

let binding_of f =
  let widths = Roles.(to_list (map2 port_names port_widths ~f:(fun n w -> (n, w)))) in
  let unknown =
    Names.fold
      (fun n _ acc ->
        if List.mem_assoc n widths then acc else Printf.sprintf "unknown role %s" n :: acc)
      f.roles []
  in
  let wrong =
    List.filter_map
      (fun (n, w) ->
        match Names.find_opt n f.roles with
        | None -> Some (Printf.sprintf "role %s is missing" n)
        | Some r when r.width <> w ->
            Some (Printf.sprintf "role %s: width %d, the profile has %d" n r.width w)
        | Some r when r.path = [] -> Some (Printf.sprintf "role %s has an empty path" n)
        | Some _ -> None)
      widths
  in
  if f.profile <> Profile.id then Error (Printf.sprintf "profile %S is not %S" f.profile Profile.id)
  else
    match wrong @ List.rev unknown with
    | _ :: _ as l -> Error (String.concat "; " l)
    | [] ->
        let paths =
          Roles.map Roles.port_names ~f:(fun n -> String.concat "." (Names.find n f.roles).path)
        in
        Ok
          {
            binding = { Profile.name = f.name; description = f.description; rule = f.rule; paths };
            trace = f.trace_ref;
          }

let of_string ?(file = "rk86 manifest") s =
  Result.bind (Jsont_bytesrw.decode_string ~file file_c s) (fun f ->
      Result.map_error (fun e -> file ^ ": " ^ e) (binding_of f))

let load file =
  match In_channel.with_open_bin file In_channel.input_all with
  | s -> of_string ~file s
  | exception Sys_error e -> Error e
