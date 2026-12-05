let jsonl m evs =
  Hwfrp_sinks.Lines.to_string
    (Seq.cons (Events.header m) (Seq.filter_map Events.to_json (List.to_seq evs)))

let text evs = Hwfrp_sinks.Lines.to_string (Seq.filter_map Events.to_text (List.to_seq evs))
let read f = In_channel.with_open_bin f In_channel.input_all
let write_file f s = Out_channel.with_open_bin f (fun oc -> Out_channel.output_string oc s)
let ( // ) = Filename.concat

let copy src dst =
  In_channel.with_open_bin src (fun ic ->
      Out_channel.with_open_bin dst (fun oc ->
          let b = Bytes.create 65536 in
          let rec go () =
            match In_channel.input ic b 0 (Bytes.length b) with
            | 0 -> ()
            | n ->
                Out_channel.output oc b 0 n;
                go ()
          in
          go ()))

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

(* the trace and the manifest naming it *)
let store ~dir (m : Manifest.t) ~trace =
  if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
  let data = read trace in
  let m =
    {
      m with
      trace =
        Some
          {
            file = "trace.fst";
            format = "fst";
            sha256 = Sha256.hex data;
            bytes = String.length data;
          };
    }
  in
  write_file (dir // "trace.fst") data;
  write_file (dir // "manifest.json") (Manifest.to_string m)

let save ?jsonl ?text ?perfetto ?export ?print m evs =
  try
    Option.iter (fun (dir, trace) -> store ~dir m ~trace) export;
    let paths file name =
      Option.to_list file @ List.map (fun (dir, _) -> dir // name) (Option.to_list export)
    in
    with_files (paths jsonl "events.jsonl") (fun jsonl ->
        with_files (paths text "events.txt") (fun text ->
            with_perfetto (paths perfetto "perfetto.json") (fun perfetto ->
                Ok (stream m ~jsonl ~text:(Option.to_list print @ text) ?perfetto evs))))
  with Sys_error e -> Error e

let write ~dir m ~trace evs = Result.map ignore (save ~export:(dir, trace) m (List.to_seq evs))

let replay ~dir =
  match Manifest.load (dir // "manifest.json") with
  | Error e -> Error e
  | Ok m -> (
      match m.trace with
      | None -> Error "the exported manifest names no trace"
      | Some t -> (
          let path = dir // t.file in
          match read path with
          | exception Sys_error e -> Error e
          | data -> (
              if Sha256.hex data <> t.sha256 then
                Error
                  (Printf.sprintf "%s: SHA-256 %s, the manifest records %s" t.file (Sha256.hex data)
                     t.sha256)
              else
                match Observe.run m (Hwfrp_native.open_file path) with
                | Error l -> Error (String.concat "; " l)
                | Ok r ->
                    let want =
                      [
                        ("events.jsonl", jsonl m r.events);
                        ("events.txt", text r.events);
                        ("perfetto.json", Perfetto.render m r.events);
                      ]
                    in
                    Ok
                      (List.filter_map
                         (fun (f, s) ->
                           if (try read (dir // f) with Sys_error _ -> "") = s then None
                           else Some f)
                         want))))
