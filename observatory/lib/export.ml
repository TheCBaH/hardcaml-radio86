let jsonl m evs =
  Hwfrp_sinks.Lines.to_string
    (Seq.cons (Events.header m) (Seq.filter_map Events.to_json (List.to_seq evs)))

let text evs = Hwfrp_sinks.Lines.to_string (Seq.filter_map Events.to_text (List.to_seq evs))
let ( // ) = Filename.concat
let version = 2
let chunk = 65536

let copy ?(each = fun _ _ -> ()) src dst =
  In_channel.with_open_bin src (fun ic ->
      Out_channel.with_open_bin dst (fun oc ->
          let b = Bytes.create chunk in
          let rec go () =
            match In_channel.input ic b 0 chunk with
            | 0 -> ()
            | n ->
                Out_channel.output oc b 0 n;
                each b n;
                go ()
          in
          go ()))

(* the SHA-256 and the size of a file *)
let digest path =
  In_channel.with_open_bin path (fun ic ->
      let sha = Sha256.init () and b = Bytes.create chunk in
      let rec go size =
        match In_channel.input ic b 0 chunk with
        | 0 -> (Sha256.finish sha, size)
        | n ->
            Sha256.feed sha b 0 n;
            go (size + n)
      in
      go 0)

let same_bytes a b =
  In_channel.with_open_bin a (fun x ->
      In_channel.with_open_bin b (fun y ->
          let rec go left =
            left = 0
            ||
            let n = min left chunk in
            In_channel.really_input_string x n = In_channel.really_input_string y n && go (left - n)
          in
          let length = In_channel.length x in
          length = In_channel.length y && go (Int64.to_int length)))

(* by content *)
let format_of path =
  match Hwfrp_native.open_file path with
  | exception e -> Error (Printf.sprintf "%s: %s" path (Printexc.to_string e))
  | tr ->
      let f = match Hwfrp.Trace.format tr with `Vcd -> "vcd" | `Fst -> "fst" in
      Hwfrp.Trace.close tr;
      Ok f

(* The renderings, each written as the events are pulled; the number of events. *)
let stream m ~jsonl ~text ?perfetto evs =
  let count = ref 0 in
  let line s oc =
    output_string oc s;
    output_char oc '\n'
  in
  let each ocs render e =
    if ocs <> [] then Option.iter (fun s -> List.iter (line s) ocs) (render e)
  in
  List.iter (line (Events.header m)) jsonl;
  let evs =
    Seq.map
      (fun e ->
        incr count;
        each jsonl Events.to_json e;
        each text Events.to_text e;
        e)
      evs
  in
  (match perfetto with Some oc -> Perfetto.output oc m evs | None -> Seq.iter ignore evs);
  !count

let rec with_files paths f =
  match paths with
  | [] -> f []
  | p :: rest -> Out_channel.with_open_bin p (fun oc -> with_files rest (fun ocs -> f (oc :: ocs)))

(* The events are pulled once: for more than one Perfetto file, one is written aside and copied. *)
let with_perfetto paths f =
  match paths with
  | [] -> f None
  | [ p ] -> Out_channel.with_open_bin p (fun oc -> f (Some oc))
  | _ ->
      let tmp = Filename.temp_file "perfetto" ".json" in
      Fun.protect
        ~finally:(fun () -> Sys.remove tmp)
        (fun () ->
          let x = Out_channel.with_open_bin tmp (fun oc -> f (Some oc)) in
          List.iter (copy tmp) paths;
          x)

(* The trace, copied in pieces and hashed on the way. The copy goes aside first: the trace may be
   the one [dir] already holds. *)
let copy_trace ~dir ~trace =
  if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
  let tmp = dir // "trace.tmp" in
  let sha = Sha256.init () and bytes = ref 0 in
  copy trace tmp ~each:(fun b n ->
      Sha256.feed sha b 0 n;
      bytes := !bytes + n);
  match format_of tmp with
  | Error e ->
      Sys.remove tmp;
      Error e
  | Ok format ->
      let file = "trace." ^ format in
      Sys.rename tmp (dir // file);
      Ok { Manifest.file; format; sha256 = Sha256.finish sha; bytes = !bytes }

(* the copy and the manifest naming it *)
let store ~dir (m : Manifest.t) ~trace =
  Result.map
    (fun trace ->
      let m = { m with trace = Some trace; export_version = Some version } in
      Out_channel.with_open_bin (dir // "manifest.json") (fun oc ->
          Out_channel.output_string oc (Manifest.to_string m)))
    (copy_trace ~dir ~trace)

let check_trace ~dir (t : Manifest.trace_ref) =
  let path = dir // t.file in
  try
    let sha256, _ = digest path in
    if sha256 <> t.sha256 then
      Error (Printf.sprintf "%s: SHA-256 %s, the manifest records %s" t.file sha256 t.sha256)
    else Result.map (fun format -> (path, format)) (format_of path)
  with Sys_error e -> Error e

let save ?jsonl ?text ?perfetto ?export ?print m evs =
  try
    let stored = match export with None -> Ok () | Some (dir, trace) -> store ~dir m ~trace in
    let paths file name =
      Option.to_list file @ List.map (fun (dir, _) -> dir // name) (Option.to_list export)
    in
    Result.bind stored (fun () ->
        with_files (paths jsonl "events.jsonl") (fun jsonl ->
            with_files (paths text "events.txt") (fun text ->
                with_perfetto (paths perfetto "perfetto.json") (fun perfetto ->
                    Ok (stream m ~jsonl ~text:(Option.to_list print @ text) ?perfetto evs)))))
  with Sys_error e -> Error e

let write ~dir m ~trace evs = Result.map ignore (save ~export:(dir, trace) m (List.to_seq evs))

type replayed = { differs : string list; legacy : bool }

(* The recorded format against the content. Exports without a version called every trace an FST
   named [trace.fst]. *)
let check_format (m : Manifest.t) (t : Manifest.trace_ref) content =
  if t.format = content then Ok false
  else if m.export_version = None && t.file = "trace.fst" && t.format = "fst" && content = "vcd"
  then Ok true
  else
    Error (Printf.sprintf "%s: the content is %s, the manifest records %s" t.file content t.format)

(* the renderings regenerated into files aside, then compared with those of [dir] *)
let regenerate ~dir m path =
  let names = [ "events.jsonl"; "events.txt"; "perfetto.json" ] in
  let aside = List.map (fun n -> (n, Filename.temp_file "replay" n)) names in
  let tmp n = List.assoc n aside in
  Fun.protect
    ~finally:(fun () -> List.iter (fun (_, f) -> Sys.remove f) aside)
    (fun () ->
      let render =
        save ~jsonl:(tmp "events.jsonl") ~text:(tmp "events.txt") ~perfetto:(tmp "perfetto.json") m
      in
      match Observe.with_events m (Hwfrp_native.open_file path) render with
      | Error l -> Error (String.concat "; " l)
      | Ok (Error e, _) -> Error e
      | Ok (Ok _, _) ->
          let differs n = not (try same_bytes (dir // n) (tmp n) with Sys_error _ -> false) in
          Ok (List.filter differs names))

let replay ~dir =
  let ( let* ) = Result.bind in
  let* m = Manifest.load (dir // "manifest.json") in
  let* () =
    match m.export_version with
    | Some v when v <> version -> Error (Printf.sprintf "export version %d is not %d" v version)
    | _ -> Ok ()
  in
  let* t = Option.to_result ~none:"the exported manifest names no trace" m.trace in
  let* path, content = check_trace ~dir t in
  try
    let* legacy = check_format m t content in
    let* differs = regenerate ~dir m path in
    Ok { differs; legacy }
  with Sys_error e -> Error e
