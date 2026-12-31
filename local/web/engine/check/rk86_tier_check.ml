(* [set_tier] against engines that were in the new tier from boot: from a switch at clock C the
   records after the one at C are equal, and the one at C has their values. *)
module Clock = Rk86_clock
module Samples = Rk86_stream.Samples
module Session = Rk86_session.Session

let program = String.init 0x100 (fun i -> Char.chr (i * 7 land 0xff))
let sha256 = Session.digest program

let actions =
  Session.
    [
      (2_000, Keys { keys = 1L; modifiers = 1 });
      (30_000, Reset);
      (60_000, Load { sha256; entry = 0 });
      (110_000, Keys { keys = 0L; modifiers = 0 });
    ]

let last = 130_000

(* the boot's RESET and its fall, a marker not yet in a batch, the RESETs and the load *)
let points = [ 0; 1; 4; 5; 2_000; 30_000; 30_002; 30_004; 60_100; 92_772; 100_001 ]

module Make (E : Rk86_session.Engine.S) = struct
  (* the entries of a run of [tier] with [switches], in order *)
  let record ?(switches = []) tier =
    let e = E.create ~tier ~images:(fun ~sha256:_ -> program) ~image:"" () in
    let seen = ref [] in
    let run_to c =
      let clocks = c - Clock.to_int (E.cycle e) in
      if clocks > 0 then
        let header = E.header e in
        match Samples.Reader.batch header (E.run e ~clocks ()) ~f:(fun x -> seen := x :: !seen) with
        | Ok _ -> ()
        | Error m -> failwith m
    in
    let switch tier =
      E.set_tier e tier;
      let header = Samples.header ~tier ~watch:(E.header e).watch in
      if E.header e <> header then failwith "the header is not the new tier's";
      if E.header_bytes e <> Samples.Writer.header (Samples.Writer.create header) then
        failwith "the encoded header is not the new tier's"
    in
    let points = List.sort_uniq compare (List.map fst actions @ List.map fst switches) in
    List.iter
      (fun c ->
        run_to c;
        List.iter (fun (at, a) -> if at = c then E.apply e a) actions;
        List.iter (fun (at, tier) -> if at = c then switch tier) switches)
      points;
    run_to last;
    E.close e;
    List.rev !seen

  let cycle x = Clock.to_int (Samples.entry_cycle x)

  (* the values of the roles of [tier] at [c], from the full tier's records *)
  let values full tier c =
    let latest =
      List.fold_left
        (fun v -> function Samples.Record r when Clock.to_int r.cycle <= c -> r.values | _ -> v)
        [||] full
    in
    let names = List.map fst (Samples.roles Full) in
    Array.of_list
      (List.map
         (fun (n, _) -> latest.(Option.get (List.find_index (String.equal n) names)))
         (Samples.roles tier))

  let expected ~full ~from ~to_ c =
    let before = List.filter (fun x -> cycle x < c) from in
    let at, after =
      List.partition (fun x -> cycle x = c) (List.filter (fun x -> cycle x >= c) to_)
    in
    let markers, records =
      List.partition (function Samples.Marker _ -> true | Record _ -> false) at
    in
    fun tier ->
      let record =
        match records with
        | [] ->
            [
              Samples.Record
                { cycle = Clock.of_int c; tags = 0; fetch = None; values = values full tier c };
            ]
        | r -> r
      in
      (* not [@], nor [=] on the whole list: Melange takes a frame of the stack for each entry *)
      List.rev_append (List.rev before) (List.rev_append (List.rev (markers @ record)) after)

  let main () =
    let full = record Full and console = record Console in
    let other : Samples.tier -> Samples.tier = function Full -> Console | Console -> Full in
    let stream : Samples.tier -> _ = function Full -> full | Console -> console in
    let name : Samples.tier -> string = function Full -> "full" | Console -> "console" in
    let check what tier ~switches c =
      let got = record ~switches tier in
      let target = snd (List.nth switches (List.length switches - 1)) in
      let want = expected ~full ~from:(stream tier) ~to_:(stream target) c target in
      let ok = List.equal ( = ) got want in
      if not ok then begin
        let rec first k = function
          | x :: xs, y :: ys when x = y -> first (k + 1) (xs, ys)
          | x :: _, _ -> Printf.printf "  differs at entry %d, clock %d\n" k (cycle x)
          | [], _ -> Printf.printf "  ends at entry %d\n" k
        in
        first 0 (got, want)
      end;
      Printf.printf "%s at %d: %s\n" what c (if ok then "as from boot" else "DIFFERS")
    in
    List.iter
      (fun tier ->
        let to_ = other tier in
        let what = name tier ^ " to " ^ name to_ in
        List.iter (fun c -> check what tier ~switches:[ (c, to_) ] c) points;
        check (what ^ ", three times over") tier
          ~switches:[ (40_000, to_); (40_000, tier); (40_000, to_) ]
          40_000;
        let same = record ~switches:[ (40_000, tier) ] tier in
        Printf.printf "%s to %s changes nothing: %b\n" (name tier) (name tier)
          (List.equal ( = ) same (stream tier)))
      [ Samples.Full; Console ]
end
