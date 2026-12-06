module Bundle = I8080_trace.Export

let ( // ) = Filename.concat
let ( let* ) = Result.bind

let open_trace file =
  try Ok (Hwfrp_native.open_file file)
  with e -> Error (Printf.sprintf "%s: %s" file (Printexc.to_string e))

let rec with_files paths f =
  match paths with
  | [] -> f []
  | p :: rest -> Out_channel.with_open_bin p (fun oc -> with_files rest (fun ocs -> f (oc :: ocs)))

let line oc s =
  output_string oc s;
  output_char oc '\n'

(* the renderings, each written as the events are pulled *)
let render b tr ~jsonl ~text ~print =
  with_files jsonl (fun jsonl ->
      with_files text (fun text ->
          let text = Option.to_list print @ text in
          List.iter (fun oc -> line oc (Events.header b)) jsonl;
          let each ocs render e =
            if ocs <> [] then Option.iter (fun s -> List.iter (fun oc -> line oc s) ocs) (render e)
          in
          Observe.fold b tr ~init:() ~f:(fun () e ->
              each jsonl Events.to_json e;
              each text Events.to_text e)
          |> Result.map snd
          |> Result.map_error (String.concat "\n")))

let store ~dir b ~trace =
  let* t = Bundle.copy_trace ~dir ~trace in
  Out_channel.with_open_bin (dir // "manifest.json") (fun oc ->
      output_string oc (Binding_file.to_string { binding = b; trace = Some t }));
  Ok ()

let observe ?jsonl ?text ?export ?print b ~trace =
  try
    let* tr = open_trace trace in
    let* () = Result.map_error (String.concat "\n") (Observe.bind_check b tr) in
    let* () = match export with Some dir -> store ~dir b ~trace | None -> Ok () in
    let paths file name =
      Option.to_list file @ Option.to_list (Option.map (fun d -> d // name) export)
    in
    render b tr ~jsonl:(paths jsonl "events.jsonl") ~text:(paths text "events.txt") ~print
  with Sys_error e -> Error e

(* regenerated into files aside, then compared with those of the bundle *)
let regenerate ~dir b path =
  let aside =
    List.map (fun n -> (n, Filename.temp_file "rk86" n)) [ "events.jsonl"; "events.txt" ]
  in
  let tmp n = List.assoc n aside in
  Fun.protect
    ~finally:(fun () -> List.iter (fun (_, f) -> Sys.remove f) aside)
    (fun () ->
      let* _ = observe ~jsonl:(tmp "events.jsonl") ~text:(tmp "events.txt") b ~trace:path in
      let differs (n, f) = not (try Bundle.same_bytes (dir // n) f with Sys_error _ -> false) in
      Ok (List.map fst (List.filter differs aside)))

let replay ~dir =
  let* m = Binding_file.load (dir // "manifest.json") in
  let* t = Option.to_result ~none:"the exported manifest names no trace" m.trace in
  let* path, format = Bundle.check_trace ~dir t in
  if format <> t.format then
    Error (Printf.sprintf "%s: the content is %s, the manifest records %s" t.file format t.format)
  else regenerate ~dir m.binding path
