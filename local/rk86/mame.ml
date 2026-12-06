(* The MAME side of a case: the plan that local/rk86/mame/rk86.lua reads. It is lines of words:

     case <name>
     ram <file>                                       the RAM image the run starts from
     checkpoint prompt | <aaaa>
     gap <n>                                          the least time between a key's release and the
                                                      next press, in CPU clocks
     press <name> <line> <mask> <down> <hold>         <down> in CPU clocks after the monitor first
     press <name> <line> <mask> <down> stamp <k> <n>  waits for a key; its ioport field is
                                                      LINE<line> and <mask> *)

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
  Printf.sprintf "case %s\nram %s\ngap %d\ncheckpoint %s\n%s" name ram Keyboard.gap
    (match c.checkpoint with Prompt -> "prompt" | Fetch a -> Printf.sprintf "%04x" a)
    (String.concat "" presses)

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

let width = 468
let height = 300
let columns = 78
let rows = 30

(* the 8275 parameters the monitor programs (the screen's cells are those of its Reset command) *)
let params = (0x4d, 0x1d, 0x99, 0x93)
let lit pixels ~x ~y = Char.code pixels.[((y * width) + x) * 4] > 0x40

(* the code of the glyph a cell of the bitmap shows, among [codes] *)
let glyph pixels ~column ~row ~codes =
  let cell =
    Array.init 10 (fun line ->
        let dots = ref 0 in
        for dot = 0 to Glyph.width - 1 do
          if lit pixels ~x:((column * Glyph.width) + dot) ~y:((row * 10) + line) then
            dots := !dots lor (1 lsl (Glyph.width - 1 - dot))
        done;
        !dots)
  in
  List.find_opt (fun c -> Glyph.render ~params c = cell) codes

let hex_digits = List.init 16 (fun i -> Char.code "0123456789ABCDEF".[i])

(* the two hex digits of a stamp: row 0, columns 70 and 71 *)
let stamp pixels =
  let digit column =
    Option.bind (glyph pixels ~column ~row:0 ~codes:hex_digits) (fun c ->
        Some (if c >= Char.code 'A' then c - Char.code 'A' + 10 else c - Char.code '0'))
  in
  match (digit 70, digit 71) with Some h, Some l -> Some ((h * 16) + l) | _ -> None

let clock = 16e6 /. 9.
let u16 ram a = Char.code ram.[a] lor (Char.code ram.[a + 1] lsl 8)

type check = { name : string; verdict : (unit, string) result }

let check ~(case : Case.t) ~events ~ram ~sel ~prev =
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
    match List.rev case.keys with
    | { hold = Stamp { count = k; _ }; _ } :: _ ->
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
    | _ -> []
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
  (run :: markers) @ ram_checks @ (geometry :: prompt_row) @ (after_cutoff :: held) @ stamp_checks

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
