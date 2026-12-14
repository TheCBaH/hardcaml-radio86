(* The CPU time to read and to decode a recorded sample stream, the best of several runs. The stream is
   recorded once, so two builds of the decoder are compared on the same bytes.
   usage: decode_bench FILE, which records FILE.TIER first when it is absent: they hold the machine's
   bytes. *)
module Samples = Rk86_observe.Samples
module Decode = Rk86_engine.Decode
module E = Rk86_engine_batched

let slice = 250_000
let runs = 9

let write file parts =
  Out_channel.with_open_bin file (fun oc ->
      List.iter
        (fun p ->
          output_binary_int oc (String.length p);
          output_string oc p)
        parts)

let read file =
  In_channel.with_open_bin file (fun ic ->
      let rec go acc =
        match In_channel.input_byte ic with
        | None -> List.rev acc
        | Some b ->
            seek_in ic (pos_in ic - 1);
            let n = input_binary_int ic in
            go (really_input_string ic n :: acc)
      in
      go [])

let record file ~tier ~slices =
  let e = E.create ~tier ~image:"" () in
  let header = E.header_bytes e in
  let batches = List.init slices (fun _ -> E.run e ~clocks:slice ()) in
  E.close e;
  write file (header :: batches)

let best f =
  List.fold_left min infinity
    (List.init runs (fun _ ->
         Gc.compact ();
         let start = Sys.time () in
         f ();
         Sys.time () -. start))

let measure name file =
  let header, batches = match read file with h :: b -> (h, b) | [] -> failwith "empty" in
  let header = fst (Result.get_ok (Samples.Reader.header header)) in
  let records = ref 0 in
  let count = function Samples.Record _ -> incr records | Marker _ -> () in
  List.iter (fun b -> ignore (Result.get_ok (Samples.Reader.batch header b ~f:count))) batches;
  let reader =
    best (fun () ->
        List.iter
          (fun b -> ignore (Result.get_ok (Samples.Reader.batch header b ~f:ignore)))
          batches)
  in
  let decode =
    best (fun () ->
        let d = Decode.create ~resolve:(fun ~sha256 -> failwith sha256) header in
        List.iter (fun b -> ignore (Sys.opaque_identity (Result.get_ok (Decode.batch d b)))) batches)
  in
  let ns s = s *. 1e9 /. float_of_int !records in
  Printf.printf "%-7s %d records: read %.2f ns, decode %.1f ns a record\n%!" name !records
    (ns reader) (ns decode)

let () =
  let file =
    match Sys.argv with [| _; file |] -> file | _ -> failwith "usage: decode_bench FILE"
  in
  List.iter
    (fun (tier, name, slices) ->
      let file = file ^ "." ^ name in
      if not (Sys.file_exists file) then record file ~tier ~slices;
      measure name file)
    [ (Samples.Console, "console", 64); (Full, "full", 8) ]
