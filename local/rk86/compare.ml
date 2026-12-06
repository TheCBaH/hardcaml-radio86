(* A case on the RTL and on MAME, compared (rk86_observe compare). Their clocks differ (the RTL's
   prompt comes 16% later than MAME's), so what is compared is the order of the runs' marks, the
   settled grid of glyph classes and the RAM at the case's checkpoint. *)

type side = {
  events : Mame.event list;
  ram : string;  (** at the checkpoint, or empty *)
  selected : Grid.t option;
  previous : Grid.t option;  (** the field before it *)
}

let params = Mame.params

(** The RAM the machines must agree on at the checkpoint, over the memory below the monitor, the
    video RAM and the monitor's variables: its cursor, the registers it saved, the command it parsed
    and the line it read. Its stack, the scratch of its keyboard scan and the program's are left. *)
let ranges =
  [ (0x0000, 0x75ff); (0x7600, 0x7603); (0x7606, 0x7606); (0x7614, 0x7652); (0x76d0, 0x7ff3) ]

type t = {
  checks : Mame.check list;
  differing_cells : int;
  differing_bytes : int;
  compared_bytes : int;
  differences : (int * int) list;  (** address ranges of the differing bytes *)
}

(* a run of differing addresses is one range; at most [limit] of them, the last taking the rest *)
let merge ~limit addrs =
  let rec go acc = function
    | [] -> List.rev acc
    | a :: rest -> (
        match acc with
        | (first, last) :: acc' when a = last + 1 || List.length acc >= limit ->
            go ((first, a) :: acc') rest
        | _ -> go ((a, a) :: acc) rest)
  in
  go [] addrs

let ram_differences a b =
  List.concat_map
    (fun (first, last) ->
      List.filter (fun addr -> a.[addr] <> b.[addr]) (List.init (last - first + 1) (( + ) first)))
    ranges

let compared_bytes = List.fold_left (fun n (first, last) -> n + last - first + 1) 0 ranges
let marks events = List.filter_map (function Mame.Mark (n, _) -> Some n | _ -> None) events

(* whether the last key was still down at the checkpoint, and the time of the last key's release *)
let held_at_checkpoint (case : Case.t) events =
  match List.rev case.keys with
  | [] -> None
  | key :: _ ->
      let checkpoint =
        List.find_map (function Mame.Mark (("fe63" | "entry"), at) -> Some at | _ -> None) events
      in
      let up =
        List.find_map
          (function
            | Mame.Key { down = false; name; at } when name = key.name -> Some at | _ -> None)
          events
      in
      Option.bind checkpoint (fun cp -> Option.map (fun up -> up > cp) up)

let late_write events = List.find_map (function Mame.Late l -> Some l | _ -> None) events

let run ~(case : Case.t) ~(mame : side) ~(rtl : side) =
  let c name verdict = { Mame.name; verdict } in
  let ok b msg = if b then Ok () else Error msg in
  let ( >>= ) r f = Result.bind r f in
  let finished events =
    List.exists (function Mame.Done "ok" -> true | _ -> false) events
    && not (List.exists (function Mame.Timeout _ -> true | _ -> false) events)
  in
  let runs =
    c "both_runs_finished" (ok (finished mame.events && finished rtl.events) "a run did not finish")
  in
  let aligned =
    c "marks_in_order"
      ( ok
          (List.length (List.filter (( = ) "f836") (marks rtl.events)) = 1)
          "not one f836 mark in the RTL"
      >>= fun () ->
        ok
          (marks mame.events = marks rtl.events)
          (Printf.sprintf "MAME: %s; RTL: %s"
             (String.concat " " (marks mame.events))
             (String.concat " " (marks rtl.events))) )
  in
  let held =
    c "last_key_phase"
      (ok
         (held_at_checkpoint case mame.events = held_at_checkpoint case rtl.events)
         "the last key is let go at another phase of the monitor")
  in
  let ram_checks =
    if String.length mame.ram = Ram.words && String.length rtl.ram = Ram.words then
      let d = ram_differences mame.ram rtl.ram in
      ([ c "ram_at_checkpoint" (ok (d = []) (Printf.sprintf "%d bytes differ" (List.length d))) ], d)
    else ([ c "ram_at_checkpoint" (Error "no RAM") ], [])
  in
  let ram_checks, ram_diff = ram_checks in
  let plain =
    c "rtl_cells_plain"
      (match List.find_map (function Mame.Odd n -> Some n | _ -> None) rtl.events with
      | Some 0 -> Ok ()
      | Some n -> Error (Printf.sprintf "%d cells with attributes or highlight" n)
      | None -> Error "no count")
  in
  let grids =
    match (mame.selected, rtl.selected) with
    | Some a, Some b ->
        let unscanned = List.length (List.filter (( = ) Grid.unmatched) (Array.to_list b)) in
        let d = Grid.differences a b in
        ( [
            c "rtl_cells_scanned"
              (ok (unscanned = 0) (Printf.sprintf "%d cells not scanned" unscanned));
            c "grids_match"
              (ok (d = [])
                 (Printf.sprintf "%d cells differ, from %s" (List.length d)
                    (String.concat " "
                       (List.filteri
                          (fun i _ -> i < 6)
                          (List.map (fun (r, c) -> Printf.sprintf "%d,%d" r c) d)))));
          ],
          List.length d )
    | _ -> ([ c "grids_match" (Error "no grid") ], 0)
  in
  let grid_checks, differing_cells = grids in
  let stamps =
    match Case.stamp case with
    | None -> []
    | Some k ->
        let shown side = Option.bind side.selected (Grid.stamp ~params) in
        let before side = Option.bind side.previous (Grid.stamp ~params) in
        [
          c "stamps_match"
            (ok
               (shown mame = Some k
               && shown rtl = Some k
               && before mame = Some (k - 1)
               && before rtl = Some (k - 1))
               (Printf.sprintf "stamps: MAME %s (before %s), RTL %s (before %s), expected %d"
                  (Option.fold ~none:"none" ~some:string_of_int (shown mame))
                  (Option.fold ~none:"none" ~some:string_of_int (before mame))
                  (Option.fold ~none:"none" ~some:string_of_int (shown rtl))
                  (Option.fold ~none:"none" ~some:string_of_int (before rtl))
                  k));
          (* every counted field's two digits are written before the row 0 fill that follows it *)
          c "stamp_write_before_prefetch_rtl"
            (let groups =
               List.fold_left
                 (fun acc -> function
                   | Mame.Counter { value; at } -> (value, at, []) :: acc
                   | Mame.Cell cell -> (
                       match acc with
                       | (v, at, cs) :: rest -> (v, at, cell :: cs) :: rest
                       | [] -> acc)
                   | _ -> acc)
                 [] rtl.events
               |> List.rev
             in
             let counted = List.filter (fun (v, _, _) -> v >= 1) groups in
             let counted =
               match List.rev counted with (_, _, []) :: rest -> List.rev rest | _ -> counted
             in
             let row0s =
               List.filter_map (function Mame.Row0 { at; _ } -> Some at | _ -> None) rtl.events
             in
             if counted = [] then Error "no counted field"
             else
               List.fold_left
                 (fun r (value, at, cells) ->
                   r >>= fun () ->
                   let next = List.find_opt (fun r0 -> r0 > at) row0s in
                   let addrs =
                     List.sort_uniq compare (List.map (fun (x : Mame.cell) -> x.addr) cells)
                   in
                   ok
                     (addrs = [ 0x7716; 0x7717 ]
                     && List.for_all
                          (fun (x : Mame.cell) ->
                            match next with Some r0 -> x.at < r0 | None -> true)
                          cells)
                     (Printf.sprintf "counter %d: the stamp is not written before the next fill"
                        value))
                 (Ok ()) counted);
        ]
  in
  let late =
    match case.cutoff with
    | Release -> []
    | Write addr -> (
        match (late_write rtl.events, rtl.selected, rtl.previous) with
        | Some w, Some sel, Some prev ->
            let k = addr - 0x76d0 in
            let class_ = (Glyph.classes ~params).(w.data) in
            let cell g = Grid.get g ~row:(k / Grid.columns) ~column:(k mod Grid.columns) in
            let row =
              List.find_map (function Mame.Scanning s -> Some s.row | _ -> None) rtl.events
            in
            [
              c "late_write_after_row16_rtl"
                (match row with
                | Some r ->
                    ok (r >= 16 && r < Grid.rows) (Printf.sprintf "the raster is in row %d" r)
                | None -> Error "no raster position");
              c "late_cell_rtl"
                (ok
                   (cell sel = class_ && cell prev <> class_)
                   "the cell is not in the selected field alone");
            ]
        | _ -> [ c "late_cell_rtl" (Error "no late write") ])
  in
  {
    checks = (runs :: aligned :: held :: ram_checks) @ (plain :: grid_checks) @ stamps @ late;
    differing_cells;
    differing_bytes = List.length ram_diff;
    compared_bytes;
    differences = merge ~limit:16 ram_diff;
  }

(** What a side's files hold: its events, RAM, and bitmaps or codes as grids. [rtl] is the files of
    {!Capture.write}, the MAME side's those of rk86.lua. *)
let mame_side ~lines ~ram ~sel ~prev =
  let cursor = if String.length ram = Ram.words then Mame.cursor_cell ram else None in
  let grid p =
    Option.bind p (fun p ->
        if String.length p = Mame.width * Mame.height * 4 then Some (Mame.grid ?cursor p) else None)
  in
  { events = Mame.events lines; ram; selected = grid sel; previous = grid prev }

let rtl_side ~lines ~ram ~sel ~prev =
  let classes = Glyph.classes ~params in
  let grid text =
    Option.bind text (fun text ->
        Option.map
          (Array.map (fun code ->
               if code < 0 || code > 0x7f then Grid.unmatched else classes.(code)))
          (Grid.of_string text))
  in
  { events = Mame.events lines; ram; selected = grid sel; previous = grid prev }
