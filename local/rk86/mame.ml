(* The MAME side of a case: the plan that local/rk86/mame/rk86.lua reads. It is lines of words:

     case <name>
     ram <file>                                       the RAM image the run starts from
     checkpoint prompt | <aaaa>
     cutoff write <aaaa>                              the screen's cutoff is the first write there
     stamp <k>                                        the program counts fields: its stamp is shown
     gap <n>                                          the least time between a key's release and the
                                                      next press, in CPU clocks
     press <name> <line> <mask> <down> <hold>         <down> in CPU clocks after the monitor first
     press <name> <line> <mask> <down> stamp <k> <n>  waits for a key; its ioport field is
                                                      LINE<line> and <mask>

   A game case (its [response]) adds the sequence of {!Game}:

     game <entry> <hits>                              the program's entry, and the checkpoint's fetch
                                                      that is A
     response <aaaa> <hits>                           the fetch that is B
     play none <after>                                after A, <after> CPU clocks, nothing is pressed
     play <name> <line> <mask> <after> <hold>         or that key is, for <hold> CPU clocks at least *)

let field name =
  match Keyboard.find name with
  | Some (Matrix k) -> (k / 8, 1 lsl (k mod 8))
  | Some (Modifier k) -> (8, 1 lsl (5 + k))
  | None -> invalid_arg ("Mame.plan: no key " ^ name)

let plan ~name ~ram (c : Case.t) =
  let press at (k : Case.key) =
    let line, mask = field k.name in
    let down = at + Keyboard.gap in
    let hold, next =
      match k.hold with
      | Clocks n -> (string_of_int n, down + n)
      | Stamp { count; delay } -> (Printf.sprintf "stamp %d %d" count delay, down)
    in
    (next, Printf.sprintf "press %s %d %d %d %s\n" k.name line mask down hold)
  in
  let _, presses = List.fold_left_map press 0 c.keys in
  let game =
    match (c.entry, c.play, c.response) with
    | Some entry, Some p, Some r ->
        Printf.sprintf "game %04x %d\nresponse %04x %d\n%s" entry c.hits r.addr r.hit
          (match p.play_key with
          | None -> Printf.sprintf "play none %d\n" p.play_after
          | Some k ->
              let line, mask = field k in
              Printf.sprintf "play %s %d %d %d %d\n" k line mask p.play_after Keyboard.hold)
    | _ -> ""
  in
  Printf.sprintf "case %s\nram %s\ngap %d\ncheckpoint %s\n%s%s%s%s" name ram Keyboard.gap
    (match c.checkpoint with Prompt -> "prompt" | Fetch a -> Printf.sprintf "%04x" a)
    (match c.cutoff with Release -> "" | Write a -> Printf.sprintf "cutoff write %04x\n" a)
    (match Case.stamp c with Some k -> Printf.sprintf "stamp %d\n" k | None -> "")
    (String.concat "" presses) game

(* What MAME's run of a case leaves: <case>.lines, from rk86.lua, <case>.ram, the RAM at the
   checkpoint, and <case>.pix.sel and .pix.prev, the field that follows the retrace of the selected
   one and the one before it, as 32-bit pixels. *)

type geometry = { width : int; height : int; scan : float; frame : float }
type cell = { addr : int; data : int; at : int }

type event =
  | Mark of string * int
  | Key of { down : bool; name : string; at : int }
  | Counter of { value : int; at : int }
  | Cell of cell
  | Late of cell  (** the write that is the cutoff *)
  | Odd of int  (** the RTL's: cells of the selected field with attributes or highlight *)
  | Scanning of { row : int; field : int }  (** the RTL's: the raster at the late write *)
  | Row0 of { field : int; at : int }  (** the RTL's: the fill of a field's row 0 begins *)
  | Frame of { n : int; at : int; counter : int }
  | Cutoff of int
  | Selected of { n : int; at : int }
  | Geometry of geometry
  | Done of string
  | Timeout of string
  | Other

let parse_line line =
  let ints = List.map int_of_string_opt in
  match String.split_on_char ' ' (String.trim line) with
  | [ "mark"; name; at ] -> (
      match int_of_string_opt at with Some at -> Mark (name, at) | None -> Other)
  | [ "key"; (("down" | "up") as direction); name; at ] -> (
      match int_of_string_opt at with
      | Some at -> Key { down = direction = "down"; name; at }
      | None -> Other)
  | [ "counter"; value; at ] -> (
      match ints [ value; at ] with [ Some value; Some at ] -> Counter { value; at } | _ -> Other)
  | [ "cell"; addr; data; at ] -> (
      match ints [ addr; data; at ] with
      | [ Some addr; Some data; Some at ] -> Cell { addr; data; at }
      | _ -> Other)
  | [ "late"; addr; data; at ] -> (
      match ints [ addr; data; at ] with
      | [ Some addr; Some data; Some at ] -> Late { addr; data; at }
      | _ -> Other)
  | [ "odd"; n ] -> ( match int_of_string_opt n with Some n -> Odd n | None -> Other)
  | [ "scanning"; row; field ] -> (
      match ints [ row; field ] with
      | [ Some row; Some field ] -> Scanning { row; field }
      | _ -> Other)
  | [ "row0"; field; at ] -> (
      match ints [ field; at ] with [ Some field; Some at ] -> Row0 { field; at } | _ -> Other)
  | [ "frame"; n; at; counter ] -> (
      match ints [ n; at; counter ] with
      | [ Some n; Some at; Some counter ] -> Frame { n; at; counter }
      | _ -> Other)
  | [ "cutoff"; at ] -> ( match int_of_string_opt at with Some at -> Cutoff at | None -> Other)
  | [ "selected"; n; at ] -> (
      match ints [ n; at ] with [ Some n; Some at ] -> Selected { n; at } | _ -> Other)
  | [ "geometry"; w; h; _; scan; frame ] -> (
      match
        ( int_of_string_opt w,
          int_of_string_opt h,
          float_of_string_opt scan,
          float_of_string_opt frame )
      with
      | Some width, Some height, Some scan, Some frame -> Geometry { width; height; scan; frame }
      | _ -> Other)
  | [ "done"; status ] -> Done status
  | [ "timeout"; what; _ ] -> Timeout what
  | _ -> Other

let events text =
  List.filter_map
    (fun l -> if String.trim l = "" then None else Some (parse_line l))
    (String.split_on_char '\n' text)

let u16 ram a = Char.code ram.[a] lor (Char.code ram.[a + 1] lsl 8)
let width = 468
let height = 300
let columns = 78
let rows = 30

(* the 8275 parameters the monitor programs (the screen's cells are those of its Reset command) *)
let params = (0x4d, 0x1d, 0x99, 0x93)
let lit pixels ~x ~y = Char.code pixels.[((y * width) + x) * 4] > 0x40

(* the dots of a cell of the bitmap, a scan line to an int *)
let cell_dots pixels ~column ~row =
  Array.init 10 (fun line ->
      let dots = ref 0 in
      for dot = 0 to Glyph.width - 1 do
        if lit pixels ~x:((column * Glyph.width) + dot) ~y:((row * 10) + line) then
          dots := !dots lor (1 lsl (Glyph.width - 1 - dot))
      done;
      !dots)

(* the code of the glyph a cell of the bitmap shows, among [codes] *)
let glyph pixels ~column ~row ~codes =
  let cell = cell_dots pixels ~column ~row in
  List.find_opt (fun c -> Glyph.render ~params c = cell) codes

(* the line the cursor lights *)
let underline = (fun (_, _, p3, _) -> p3 lsr 4) params

(** The cell the cursor variables of the monitor, at 7600, give: row and column. *)
let cursor_cell ram =
  let k = u16 ram 0x7600 - 0x76d0 in
  if k < 0 || k >= Grid.columns * Grid.rows then None
  else Some (k / Grid.columns, k mod Grid.columns)

(** The classes of the glyphs of a bitmap, cell by cell; the cursor's cell is matched without the
    line the cursor lights, which blinks. *)
let grid ?cursor pixels =
  let classes = Glyph.classes ~params in
  let table = Hashtbl.create 256 in
  List.iter
    (fun code -> Hashtbl.replace table (Glyph.render ~params code) classes.(code))
    (List.init 128 Fun.id);
  let g = Grid.make Grid.unmatched in
  for row = 0 to Grid.rows - 1 do
    for column = 0 to Grid.columns - 1 do
      let cell = cell_dots pixels ~column ~row in
      if cursor = Some (row, column) then cell.(underline) <- 0;
      Grid.set g ~row ~column (Option.value (Hashtbl.find_opt table cell) ~default:Grid.unmatched)
    done
  done;
  g

(** The glyphs of a bitmap with reverse video told apart, cell by cell: for each, the (class, reversed)
    pairs it can be. The underline line is masked in the cells and in the templates, so the cursor and
    underline attribute do not matter, and a blank reversed cell can be a full block alike. *)
let attribute_grid pixels =
  let classes = Glyph.classes ~params in
  let masked dots =
    let dots = Array.copy dots in
    dots.(underline) <- 0;
    dots
  in
  let table = Hashtbl.create 512 in
  List.iter
    (fun code ->
      List.iter
        (fun rvv ->
          let key = masked (Glyph.render ~params ~rvv code) in
          let known = Option.value ~default:[] (Hashtbl.find_opt table key) in
          if not (List.mem (classes.(code), rvv) known) then
            Hashtbl.replace table key ((classes.(code), rvv) :: known))
        [ false; true ])
    (List.init 128 Fun.id);
  Array.init (Grid.columns * Grid.rows) (fun k ->
      let cell = masked (cell_dots pixels ~column:(k mod Grid.columns) ~row:(k / Grid.columns)) in
      Option.value ~default:[] (Hashtbl.find_opt table cell))

let hex_digits = List.init 16 (fun i -> Char.code "0123456789ABCDEF".[i])

(* the two hex digits of a stamp: row 0, columns 70 and 71 *)
let stamp pixels =
  let digit column =
    Option.bind (glyph pixels ~column ~row:0 ~codes:hex_digits) (fun c ->
        Some (if c >= Char.code 'A' then c - Char.code 'A' + 10 else c - Char.code '0'))
  in
  match (digit 70, digit 71) with Some h, Some l -> Some ((h * 16) + l) | _ -> None

let clock = 16e6 /. 9.

type check = { name : string; verdict : (unit, string) result }

let check ~(case : Case.t) ~events ~ram ~sel ~prev ~alt =
  let marks name =
    List.filter_map (function Mark (n, at) when n = name -> Some at | _ -> None) events
  in
  let position pred =
    let rec go i = function
      | [] -> None
      | e :: rest -> if pred e then Some i else go (i + 1) rest
    in
    go 0 events
  in
  let mark_position name = position (function Mark (n, _) -> n = name | _ -> false) in
  let stock = case.checkpoint = Case.Prompt in
  let c name verdict = { name; verdict } in
  let ok b msg = if b then Ok () else Error msg in
  let exactly name n =
    ok
      (List.length (marks name) = n)
      (Printf.sprintf "%d %s marks, not %d" (List.length (marks name)) name n)
  in
  let ( >>= ) r f = Result.bind r f in
  let ram_ok = String.length ram = Ram.words in
  let run =
    c "run"
      (match
         ( List.exists (function Done "ok" -> true | _ -> false) events,
           List.find_map (function Timeout w -> Some w | _ -> None) events )
       with
      | _, Some w -> Error ("timed out waiting for " ^ w)
      | true, None -> Ok ()
      | false, None -> Error "did not finish")
  in
  let markers =
    [
      c "f836_mark" (exactly "f836" 1);
      (if stock then
         c "prompt_marks"
           ( exactly "prompt" 1 >>= fun () ->
             exactly "fe63" 1 >>= fun () ->
             ok (mark_position "prompt" < mark_position "fe63") "an fe63 mark before the prompt" )
       else c "entry_mark" (exactly "entry" 1));
    ]
  in
  let ram_checks =
    c "ram_size" (ok ram_ok "the RAM file is not 32 KiB")
    ::
    (if not ram_ok then []
     else
       [
         c "cursor_variables"
           (ok (String.sub ram 0x7600 4 <> String.make 4 '\000') "the cursor variables are zero");
         c "expect"
           (List.fold_left
              (fun r (a, bytes) ->
                r >>= fun () ->
                ok (String.sub ram a (String.length bytes) = bytes) (Printf.sprintf "RAM at %04x" a))
              (Ok ()) case.expect);
       ])
  in
  let geometry =
    c "geometry"
      (match List.find_map (function Geometry g -> Some g | _ -> None) events with
      | Some { width = w; height = h; _ } when w = width && h = height -> (
          match sel with
          | Some p when String.length p = width * height * 4 -> Ok ()
          | _ -> Error "no bitmap of the screen's size")
      | _ -> Error "not the programmed geometry")
  in
  let prompt_row =
    match (stock, sel) with
    | true, Some pixels when ram_ok ->
        [
          c "prompt_row"
            (let row = (u16 ram 0x7600 - 0x76d0) / columns in
             if row < 0 || row >= rows then Error "the cursor is off the screen"
             else
               let any = ref false in
               for y = row * 10 to (row * 10) + 9 do
                 for x = 0 to width - 1 do
                   if lit pixels ~x ~y then any := true
                 done
               done;
               ok !any "the cursor's row is blank");
        ]
    | _ -> []
  in
  let stamp_checks =
    match Case.stamp case with
    | Some k ->
        let frame_period =
          List.find_map (function Geometry g -> Some g.frame | _ -> None) events
        in
        let scan = List.find_map (function Geometry g -> Some g.scan | _ -> None) events in
        let selected =
          List.find_map (function Selected s -> Some (s.n, s.at) | _ -> None) events
        in
        let counter_at n =
          List.find_map (function Frame f when f.n = n -> Some f.counter | _ -> None) events
        in
        let shown =
          match (sel, prev, selected) with
          | Some sel, Some prev, Some (n, _) -> Some (stamp sel, stamp prev, counter_at n)
          | _ -> None
        in
        [
          c "stamp_selected"
            (match shown with
            | Some (Some s, Some p, Some counter) ->
                ok
                  (s = counter && s = k && p = s - 1)
                  (Printf.sprintf "stamps %d (field before %d), counter %d, expected %d" s p counter
                     k)
            | _ -> Error "no stamp could be read");
          c "stamp_write_before_prefetch"
            (match (frame_period, scan) with
            | Some frame, Some scan ->
                let period = frame *. clock and row = 10. *. scan *. clock in
                (* each counter write, with the writes of the two digits that follow it *)
                let groups =
                  List.fold_left
                    (fun acc -> function
                      | Counter { value; at } -> (value, at, []) :: acc
                      | Cell c -> (
                          match acc with
                          | (v, at, cs) :: rest -> (v, at, c :: cs) :: rest
                          | [] -> acc)
                      | _ -> acc)
                    [] events
                  |> List.rev
                in
                (* the first is the program's start, and the last may be cut short by the end *)
                let counted =
                  match List.rev groups with (_, _, []) :: rest -> List.rev rest | _ -> groups
                in
                let counted = List.filter (fun (v, _, _) -> v >= 1) counted in
                if counted = [] then Error "no counted field"
                else
                  List.fold_left
                    (fun r (value, at, cells) ->
                      r >>= fun () ->
                      let retrace = Float.ceil (float_of_int at /. period) *. period in
                      let addrs =
                        List.sort_uniq compare (List.map (fun (c : cell) -> c.addr) cells)
                      in
                      ok
                        (addrs = [ 0x7716; 0x7717 ])
                        (Printf.sprintf "counter %d: %d stamp bytes written" value
                           (List.length addrs))
                      >>= fun () ->
                      ok
                        (List.for_all
                           (fun (c : cell) ->
                             float_of_int c.at < retrace && float_of_int c.at > retrace -. row)
                           cells)
                        (Printf.sprintf "counter %d: a stamp byte outside the last row" value))
                    (Ok ()) counted
            | _ -> Error "no geometry");
        ]
    | None -> []
  in
  let after_cutoff =
    c "after_cutoff"
      (match
         ( List.find_map (function Selected s -> Some s.at | _ -> None) events,
           List.find_map (function Cutoff t -> Some t | _ -> None) events )
       with
      | Some at, Some cutoff -> ok (at > cutoff) "the selected field begins before the cutoff"
      | _ -> Error "no cutoff or no selected field")
  in
  (* a key that outlasts the checkpoint: the case where the marks come while it is down *)
  let held =
    match List.rev case.keys with
    | { hold = Clocks n; name } :: _ when n >= Case.clocks 100 ->
        let checkpoint = List.hd (marks (if stock then "fe63" else "entry") @ [ max_int ]) in
        let up =
          List.find_map
            (function Key { down = false; name = n; at } when n = name -> Some at | _ -> None)
            events
        in
        [
          c "key_held_at_checkpoint"
            (match up with
            | Some at -> ok (at > checkpoint) "the last key was up at the checkpoint"
            | None -> Error "the last key was never let go");
        ]
    | _ -> []
  in
  let cursor = if ram_ok then cursor_cell ram else None in
  let grids =
    match sel with
    | Some pixels when String.length pixels = width * height * 4 ->
        let g = grid ?cursor pixels in
        let unmatched =
          List.filter_map
            (fun k ->
              if g.(k) = Grid.unmatched then Some (k / Grid.columns, k mod Grid.columns) else None)
            (List.init (Grid.columns * Grid.rows) Fun.id)
        in
        [
          c "glyphs_matched"
            (match unmatched with
            | [] -> Ok ()
            | (row, column) :: _ ->
                Error
                  (Printf.sprintf "%d cells of no glyph, the first at row %d column %d"
                     (List.length unmatched) row column));
        ]
    | _ -> []
  in
  (* the same screen at another phase of the cursor's blink: the grids agree, and the line the cursor
     lights is lit in one of them only *)
  let phases =
    match (stock, sel, alt, cursor) with
    | true, Some sel, Some alt, Some (row, column)
      when String.length sel = width * height * 4 && String.length alt = width * height * 4 ->
        let lit_underline pixels =
          let any = ref false in
          for x = column * Glyph.width to ((column + 1) * Glyph.width) - 1 do
            if lit pixels ~x ~y:((row * 10) + underline) then any := true
          done;
          !any
        in
        [
          c "glyph_prompt_both_phases"
            ( ok (grid ?cursor sel = grid ?cursor alt) "the grids of the two phases differ"
            >>= fun () ->
              ok (lit_underline sel <> lit_underline alt) "the cursor shows the same in both" );
        ]
    | true, _, None, _ -> [ c "glyph_prompt_both_phases" (Error "no second bitmap") ]
    | _ -> []
  in
  (* the late write of the cutoff: in the field the retrace of which is at a multiple of the frame
     period, after the first scan line of row 16 and before the field ends, and not shown by the
     field before the selected one *)
  let late =
    match case.cutoff with
    | Release -> []
    | Write addr ->
        let write = List.find_map (function Late l -> Some l | _ -> None) events in
        let timing =
          match (write, List.find_map (function Geometry g -> Some g | _ -> None) events) with
          | Some w, Some g ->
              let period = g.frame *. clock and line = g.scan *. clock in
              let lines = Float.rem (float_of_int w.at) period /. line in
              (* ten lines of vertical blanking come first *)
              ok
                (lines -. 10. >= 160. && lines -. 10. < 300.)
                (Printf.sprintf "the write is at scan line %.0f" (lines -. 10.))
          | _ -> Error "no late write or no geometry"
        in
        let shown =
          match (write, sel, prev) with
          | Some w, Some sel, Some prev
            when String.length sel = width * height * 4 && String.length prev = width * height * 4
            ->
              let k = addr - 0x76d0 in
              let row = k / Grid.columns and column = k mod Grid.columns in
              let classes = Glyph.classes ~params in
              let of_ g = Grid.get g ~row ~column in
              let g_sel = grid ?cursor sel and g_prev = grid ?cursor prev in
              ok
                (of_ g_sel = classes.(w.data) && of_ g_prev <> classes.(w.data))
                "the cell is not in the selected field alone"
          | _ -> Error "no bitmaps"
        in
        [ c "late_write_after_row16" timing; c "late_cell" shown ]
  in
  (run :: markers) @ ram_checks @ (geometry :: prompt_row) @ grids @ phases @ (after_cutoff :: held)
  @ stamp_checks @ late

(** What MAME's run of a game case ({!Case.t}'s [response]) left: its sequence ({!Game}) and its two
    snapshots, and the glyphs of the screen shown at A. *)
let check_game ~(case : Case.t) ~events ~text ~ram ~resp_ram ~sel ~resp =
  let c name verdict = { name; verdict } in
  let ok b msg = if b then Ok () else Error msg in
  let marks name =
    List.length (List.filter (function Mark (n, _) -> n = name | _ -> false) events)
  in
  let g = Game.parse text in
  let geometry = List.find_map (function Geometry g -> Some g | _ -> None) events in
  let tolerance =
    match geometry with Some g -> int_of_float (Float.ceil (g.frame *. clock)) | None -> 0
  in
  let size p = match p with Some p -> String.length p = width * height * 4 | None -> false in
  let cursor = if String.length ram = Ram.words then cursor_cell ram else None in
  [
    c "run"
      (match
         ( List.exists (function Done "ok" -> true | _ -> false) events,
           List.find_map (function Timeout w -> Some w | _ -> None) events )
       with
      | _, Some w -> Error ("timed out waiting for " ^ w)
      | true, None -> Ok ()
      | false, None -> Error "did not finish");
    c "f836_mark" (ok (marks "f836" = 1) "not one f836 mark");
    c "ram_sizes"
      (ok
         (String.length ram = Ram.words && String.length resp_ram = Ram.words)
         "a snapshot is not 32 KiB");
    c "geometry"
      (match geometry with
      | Some { width = w; height = h; _ } when w = width && h = height ->
          ok (size sel && size resp) "no bitmap of the screen's size"
      | _ -> Error "not the programmed geometry");
    c "glyphs_matched"
      (match sel with
      | Some pixels when size sel ->
          let n = ref 0 in
          Array.iter (fun v -> if v = Grid.unmatched then incr n) (grid ?cursor pixels);
          ok (!n = 0) (Printf.sprintf "%d cells of no glyph" !n)
      | _ -> Error "no bitmap");
    c "domain" (ok (g.domain = Some Game.Cpu) "the log is not in CPU clocks");
  ]
  @ List.map (fun (n, r) -> c n r) (Game.checks ~case ~tolerance g)

let check_codec =
  Jsont.Object.map ~kind:"check" (fun name ok detail ->
      { name; verdict = (if ok then Ok () else Error detail) })
  |> Jsont.Object.mem "name" Jsont.string ~enc:(fun c -> c.name)
  |> Jsont.Object.mem "ok" Jsont.bool ~enc:(fun c -> Result.is_ok c.verdict)
  |> Jsont.Object.mem "detail" Jsont.string ~enc:(fun c ->
      match c.verdict with Ok () -> "" | Error e -> e)
  |> Jsont.Object.error_unknown |> Jsont.Object.finish

(** The report of a run: JSON, with a member for the case and one for its checks. *)
let report ~name checks =
  let codec =
    Jsont.Object.map ~kind:"report" (fun _ checks -> checks)
    |> Jsont.Object.mem "case" Jsont.string ~enc:(fun _ -> name)
    |> Jsont.Object.mem "checks" (Jsont.list check_codec) ~enc:Fun.id
    |> Jsont.Object.error_unknown |> Jsont.Object.finish
  in
  match Jsont_bytesrw.encode_string ~format:Jsont.Indent codec checks with
  | Ok s -> s
  | Error e -> failwith e
