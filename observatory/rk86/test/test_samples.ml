open Rk86_observe
module S = Samples

let at = Rk86_clock.of_int
let binding = Bindings.top
let roles tier = S.roles tier

let index tier name =
  match List.find_index (fun (n, _) -> n = name) (roles tier) with
  | Some i -> i
  | None -> failwith ("no role " ^ name)

(* a record of [tier] with all values 0 but [set] *)
let record tier ?(tags = []) ?fetch ~cycle set : S.record =
  let values = Array.make (List.length (roles tier)) 0 in
  List.iter (fun (name, v) -> values.(index tier name) <- v) set;
  { cycle = at cycle; tags = S.tags tags; fetch; values }

let stream header batches =
  let w = S.Writer.create header in
  List.map
    (fun (entries, end_) ->
      List.iter
        (function
          | S.Record r -> S.Writer.record w r
          | Marker { cycle; marker } -> S.Writer.marker w ~cycle marker)
        entries;
      S.Writer.finish w ~end_)
    batches

let decode header batches =
  let d = Observe.of_samples binding header in
  let events =
    List.concat_map
      (fun b ->
        match Observe.decode d b with Ok (l, _) -> l | Error e -> failwith ("decode: " ^ e))
      batches
  in
  events @ Observe.close d

let print events = List.iter (fun e -> Option.iter print_endline (Events.to_text e)) events

let read header batch =
  let seen = ref [] in
  match S.Reader.batch header batch ~f:(fun e -> seen := e :: !seen) with
  | Ok b -> Ok (List.rev !seen, b)
  | Error e -> Error e

(* random streams *)

let gen_marker : S.marker QCheck.Gen.t =
  QCheck.Gen.(
    oneof
      [
        map3
          (fun applied keys modifiers -> S.Keys { applied; keys; modifiers })
          (map at (int_bound 1_000_000))
          (map Int64.of_int (int_bound max_int))
          (int_bound 7);
        return S.Reset;
        map (fun n -> S.Load_start { sha256 = String.make 64 (Char.chr (97 + n)) }) (int_bound 5);
        map (fun n -> S.Load_done { sha256 = String.make 64 (Char.chr (97 + n)) }) (int_bound 5);
      ])

let gen_entries tier : S.entry list QCheck.Gen.t =
  let open QCheck.Gen in
  let widths = Array.of_list (List.map snd (roles tier)) in
  let tag_list = [ S.Scan; Frame; Underrun; Fill; Ppi; Reset ] in
  let gen_record cycle =
    let* tags = list_size (int_bound 3) (oneof_list tag_list) in
    let* fetch = option (oneof_list Observe.Watch.monitor) in
    let* values = array_size (return (Array.length widths)) (int_bound 0xffff) in
    let values = Array.mapi (fun i v -> v land ((1 lsl widths.(i)) - 1)) values in
    let tags = S.tags (if fetch <> None then S.Fetch :: tags else tags) in
    return (S.Record { cycle = at cycle; tags; fetch; values })
  in
  let rec build n cycle acc =
    if n = 0 then return (List.rev acc)
    else
      let* gap = oneof_list [ 0; 1; 1; 2; 3; 300; 70_000 ] in
      let* is_marker = int_bound 3 in
      if is_marker = 0 then
        let* marker = gen_marker in
        let cycle = cycle + gap in
        build (n - 1) cycle (S.Marker { cycle = at cycle; marker } :: acc)
      else
        let cycle = cycle + gap in
        let* r = gen_record cycle in
        build (n - 1) (cycle + 1) (r :: acc)
  in
  let* n = int_bound 40 in
  build n 0 []

(* the entries in batches of [k], each ending where the next begins *)
let batches entries k =
  let rec go = function
    | [] -> []
    | l ->
        let n = min k (List.length l) in
        let this = List.filteri (fun i _ -> i < n) l
        and rest = List.filteri (fun i _ -> i >= n) l in
        let end_ =
          match rest with
          | e :: _ -> S.entry_cycle e
          | [] ->
              Rk86_clock.add_int
                (List.fold_left (fun m e -> max m (S.entry_cycle e)) Rk86_clock.zero this)
                1
        in
        (this, end_) :: go rest
  in
  go entries

let check name gen prop =
  let t = QCheck.Test.make ~name ~count:200 (QCheck.make gen) prop in
  match QCheck.Test.check_exn ~rand:(Random.State.make [| 86 |]) t with
  | () -> Printf.printf "%s: ok\n" name
  | exception e -> Printf.printf "%s: FAILED %s\n" name (Printexc.to_string e)

let tiers = [ S.Full; Console ]
let header tier = S.header ~tier ~watch:Observe.Watch.monitor

let%expect_test "round_trip" =
  List.iter
    (fun tier ->
      let header = header tier in
      check "round trip" (gen_entries tier) (fun entries ->
          let batches = batches entries 5 in
          let whole =
            String.concat "" (S.Writer.header (S.Writer.create header) :: stream header batches)
          in
          match S.Reader.header whole with
          | Error _ -> false
          | Ok (h, pos) ->
              h = header
              &&
              let rec go pos = function
                | [] -> pos = String.length whole
                | (entries, end_) :: rest -> (
                    match read h (String.sub whole pos (String.length whole - pos)) with
                    | Ok (seen, b) -> seen = entries && b.end_ = end_ && go (pos + b.next) rest
                    | Error _ -> false)
              in
              go pos batches))
    tiers;
  [%expect {|
    round trip: ok
    round trip: ok
    |}]

let%expect_test "batch_independence" =
  List.iter
    (fun tier ->
      let header = header tier in
      check "batch independence" (gen_entries tier) (fun entries ->
          let events k = decode header (stream header (batches entries k)) in
          let whole = events max_int in
          List.for_all (fun k -> events k = whole) [ 1; 7; 4096 ]))
    tiers;
  [%expect {|
    batch independence: ok
    batch independence: ok
    |}]

let%expect_test "header_mismatch" =
  let h = header Console in
  let refused h =
    match S.Reader.header (S.Writer.header (S.Writer.create h)) with
    | Ok _ -> print_endline "accepted"
    | Error e -> print_endline e
  in
  refused h;
  refused
    { h with roles = List.map (fun (n, w) -> if n = "scan_row" then (n, 8) else (n, w)) h.roles };
  refused { h with roles = List.filter (fun (n, _) -> n <> "frame") h.roles };
  refused { h with roles = h.roles @ [ ("tick", 1) ] };
  refused { (header Full) with roles = List.rev (roles Full) };
  let text = S.Writer.header (S.Writer.create h) in
  (match S.Reader.header ("x" ^ text) with Ok _ -> () | Error e -> print_endline e);
  (match S.Reader.header (String.sub text 0 20) with Ok _ -> () | Error e -> print_endline e);
  (match S.Reader.header "rk86-samples/1\n\001" with
  | Ok _ -> print_endline "accepted"
  | Error e -> print_endline e);
  [%expect
    {|
    accepted
    role scan_row: width 8, expected 7
    role frame: missing
    role tick: not a role of the tier
    role unsupported: out of order, expected tick
    not a rk86-samples/2 stream
    truncated at byte 18
    a rk86-samples/1 stream: this build reads rk86-samples/2 only
    |}]

let%expect_test "empty_batch" =
  let h = header Console in
  let events =
    stream h
      [
        ([], at 100);
        ([], at 100);
        ([ S.Record (record Console ~cycle:100 [ ("scan", 1) ] ~tags:[ Scan ]) ], at 150);
        ([], at 400);
      ]
  in
  let d = Observe.of_samples binding h in
  List.iter
    (fun b ->
      match Observe.decode d b with
      | Ok (l, next) -> Printf.printf "%d events, batch is %d bytes\n" (List.length l) next
      | Error e -> print_endline e)
    events;
  print (Observe.close d);
  (* a batch must begin where the last one ended *)
  (match Observe.decode d (List.hd (stream (header Console) [ ([], at 7) ])) with
  | Ok _ -> print_endline "accepted"
  | Error e -> print_endline e);
  [%expect
    {|
    0 events, batch is 3 bytes
    0 events, batch is 3 bytes
    1 events, batch is 35 bytes
    0 events, batch is 5 bytes
    @399 end tstates=0 first_t1=none
    the batch begins at clock 0, expected 400
    |}]

let%expect_test "marker_order" =
  let h = header Console in
  let marker = S.Keys { applied = at 40; keys = 4L; modifiers = 1 } in
  let scan = S.Record (record Console ~cycle:40 ~tags:[ Scan ] [ ("scan", 1); ("scan_row", 3) ]) in
  let same = [ ([ S.Marker { cycle = at 40; marker }; scan ], at 41) ] in
  let split = [ ([ S.Marker { cycle = at 40; marker } ], at 40); ([ scan ], at 41) ] in
  let early = [ ([ S.Marker { cycle = at 39; marker } ], at 40); ([ scan ], at 41) ] in
  List.iter
    (fun b ->
      print (decode h (stream h b));
      print_endline "--")
    [ same; split; early ];
  (* a marker after the record of its clock is refused *)
  (try ignore (stream h [ ([ scan; S.Marker { cycle = at 40; marker } ], at 41) ])
   with Invalid_argument e -> print_endline e);
  [%expect
    {|
    @40 action keys applied=40 keys=0000000000000004 modifiers=1
    @40 scan f=0 r=3 l=0 c=0 ch=00 attr=00
    @40 end tstates=0 first_t1=none
    --
    @40 action keys applied=40 keys=0000000000000004 modifiers=1
    @40 scan f=0 r=3 l=0 c=0 ch=00 attr=00
    @40 end tstates=0 first_t1=none
    --
    @39 action keys applied=40 keys=0000000000000004 modifiers=1
    @40 scan f=0 r=3 l=0 c=0 ch=00 attr=00
    @40 end tstates=0 first_t1=none
    --
    Samples.Writer: entry at 40 after 40
    |}]

let%expect_test "reset_release" =
  let h = header Console in
  let r cycle level = S.Record (record Console ~cycle ~tags:[ Reset ] [ ("rst_in", level) ]) in
  let entries = [ r 0 1; r 5 0; r 20 1; r 25 0 ] in
  List.iter
    (fun k ->
      print (decode h (stream h (batches entries k)));
      print_endline "--")
    [ 1; 4 ];
  [%expect
    {|
    @0 bus-reset epoch=0
    @5 reset-release
    @20 bus-reset epoch=1
    @25 reset-release
    @25 end tstates=0 first_t1=none
    --
    @0 bus-reset epoch=0
    @5 reset-release
    @20 bus-reset epoch=1
    @25 reset-release
    @25 end tstates=0 first_t1=none
    --
    |}]

(* the sizes of a number: of the reader's short path, of an int of 32 bits and of a float's range *)
let%expect_test "wide_clocks" =
  let h = header Console in
  let big s = Option.get (Rk86_clock.of_string s) in
  let gaps = [ "127"; "128"; "268435455"; "268435456"; "2147483647"; "2147483648"; "4294967296" ] in
  let cycle = ref Rk86_clock.zero in
  let entries =
    List.map
      (fun gap ->
        cycle := Rk86_clock.add !cycle (big gap);
        S.Marker { cycle = !cycle; marker = Keys { applied = !cycle; keys = -1L; modifiers = 0 } })
      gaps
  in
  let last = big "9007199254740991" in
  let split =
    List.map (fun e -> ([ e ], Rk86_clock.add_int (S.entry_cycle e) 1)) entries @ [ ([], last) ]
  in
  List.iter
    (fun batches ->
      let out = stream h batches in
      let back =
        List.map
          (fun b -> match read h b with Ok (seen, r) -> (seen, r.end_) | Error e -> failwith e)
          out
      in
      Printf.printf "%d batches: read back %b, encoded again %b\n" (List.length batches)
        (back = batches)
        (stream h back = out))
    [ [ (entries, last) ]; split; [ ([], big "4294967296") ] ];
  (* past every clock's range, and a number of eleven bytes *)
  List.iter
    (fun b -> match read h b with Ok _ -> print_endline "accepted" | Error e -> print_endline e)
    [ "\x00\x00\xff\xff\xff\xff\xff\xff\xff\xff\xff\x01"; "\x00\x00" ^ String.make 10 '\x80' ];
  [%expect
    {|
    1 batches: read back true, encoded again true
    8 batches: read back true, encoded again true
    1 batches: read back true, encoded again true
    number out of range at byte 12
    number too long at byte 12
    |}]
