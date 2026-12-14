type code =
  | Char of int
  | Enter
  | Tab
  | Backspace
  | Escape
  | Up
  | Down
  | Left
  | Right
  | Home
  | End
  | Insert
  | Delete
  | Page_up
  | Page_down
  | F of int
  | Other of int

type kind = Press | Repeat | Release
type key = { code : code; shifted : int option; base : int option; mods : int; text : int list }

let shift = 1
let alt = 2
let ctrl = 4
let has mods bit = mods land bit <> 0

type event =
  | Key of kind * key
  | Text_only of int list
  | Kitty_flags of int
  | Attributes of int list
  | Cursor of { row : int; column : int }

type t = { timeout : float; mutable buf : string; mutable since : float }

let create ?(esc_timeout = 0.025) () = { timeout = esc_timeout; buf = ""; since = 0. }
let key ?(mods = 0) ?(text = []) code = { code; shifted = None; base = None; mods; text }
let press ?mods ?text code = Key (Press, key ?mods ?text code)

type step = More | Done of event list * int

(* a control byte as the key a kitty terminal reports for it *)
let control = function
  | 0x09 -> press Tab
  | 0x0d -> press Enter
  | 0x08 | 0x7f -> press Backspace
  | 0x00 -> press ~mods:ctrl (Char 0x20)
  | b when b >= 1 && b <= 26 -> press ~mods:ctrl (Char (b + 0x60))
  | b when b >= 28 && b <= 31 -> press ~mods:ctrl (Char (b + 0x40))
  | _ -> press Escape

let with_mods extra = function
  | Key (k, key) -> Key (k, { key with mods = key.mods lor extra })
  | e -> e

(* the code point at [i] of [s] and its length; [None] if the sequence is not finished *)
let utf8 s i =
  let n = String.length s in
  let c = Char.code s.[i] in
  let len = if c < 0xc0 then 0 else if c < 0xe0 then 2 else if c < 0xf0 then 3 else 4 in
  if len = 0 then Some (None, 1)
  else if i + len > n then None
  else
    let cp = ref (c land (0xff lsr (len + 1))) and ok = ref true in
    for k = 1 to len - 1 do
      let b = Char.code s.[i + k] in
      if b land 0xc0 <> 0x80 then ok := false;
      cp := (!cp lsl 6) lor (b land 0x3f)
    done;
    Some ((if !ok then Some !cp else None), len)

let text_key cp = press ~text:[ cp ] (Char cp)

(* "a:b;c" is [[a; b]; [c]], an empty field is None *)
let params s =
  List.map
    (fun group -> List.map (fun f -> int_of_string_opt f) (String.split_on_char ':' group))
    (String.split_on_char ';' s)

let nth l i = match List.nth_opt l i with Some (Some v) -> Some v | _ -> None
let group ps i = Option.value (List.nth_opt ps i) ~default:[]
let modifiers ps = match nth (group ps 1) 0 with Some m when m >= 1 -> m - 1 | _ -> 0
let kind ps = match nth (group ps 1) 1 with Some 2 -> Repeat | Some 3 -> Release | _ -> Press

let tilde = function
  | 1 | 7 -> Some Home
  | 2 -> Some Insert
  | 3 -> Some Delete
  | 4 | 8 -> Some End
  | 5 -> Some Page_up
  | 6 -> Some Page_down
  | 11 -> Some (F 1)
  | 12 -> Some (F 2)
  | 13 -> Some (F 3)
  | 14 -> Some (F 4)
  | 15 -> Some (F 5)
  | 17 -> Some (F 6)
  | 18 -> Some (F 7)
  | 19 -> Some (F 8)
  | 20 -> Some (F 9)
  | 21 -> Some (F 10)
  | 23 -> Some (F 11)
  | 24 -> Some (F 12)
  | _ -> None

let final_code = function
  | 'A' -> Some Up
  | 'B' -> Some Down
  | 'C' -> Some Right
  | 'D' -> Some Left
  | 'H' -> Some Home
  | 'F' -> Some End
  | 'P' -> Some (F 1)
  | 'Q' -> Some (F 2)
  | 'R' -> Some (F 3)
  | 'S' -> Some (F 4)
  | _ -> None

let kitty_code = function
  | 13 -> Enter
  | 9 -> Tab
  | 127 -> Backspace
  | 27 -> Escape
  | n when n >= 57376 && n <= 57398 -> F (n - 57376 + 13)
  | n when n >= 57344 && n <= 57535 -> Other n
  | n -> Char n

let named ps code = Key (kind ps, key ~mods:(modifiers ps) code)

let csi ~prefix ~final ps =
  let ints = List.filter_map Fun.id (List.concat ps) in
  match (prefix, final) with
  | '?', 'u' -> [ Kitty_flags (match ints with f :: _ -> f | [] -> 0) ]
  | '?', 'c' -> [ Attributes ints ]
  | '\000', 'R' when match ints with [ r; _ ] -> r <> 1 | _ -> false -> (
      match ints with [ row; column ] -> [ Cursor { row; column } ] | _ -> [])
  | '\000', 'u' -> (
      let code = nth (group ps 0) 0 and text = List.filter_map Fun.id (group ps 2) in
      match code with
      | None | Some 0 -> if text = [] then [] else [ Text_only text ]
      | Some c ->
          [
            Key
              ( kind ps,
                {
                  code = kitty_code c;
                  shifted = nth (group ps 0) 1;
                  base = nth (group ps 0) 2;
                  mods = modifiers ps;
                  text;
                } );
          ])
  | '\000', '~' -> (
      match Option.bind (nth (group ps 0) 0) tilde with
      | Some code ->
          [
            Key
              ( kind ps,
                {
                  code;
                  shifted = None;
                  base = None;
                  mods = modifiers ps;
                  text = List.filter_map Fun.id (group ps 2);
                } );
          ]
      | None -> [])
  | '\000', 'Z' -> [ Key (kind ps, key ~mods:(modifiers ps lor shift) Tab) ]
  | '\000', f -> ( match final_code f with Some c -> [ named ps c ] | None -> [])
  | _ -> []

let is_final c = c >= '@' && c <= '~'

(* the CSI at [i] (the byte after ESC [) *)
let parse_csi s i =
  let n = String.length s in
  let j = ref i in
  while !j < n && s.[!j] >= '\x20' && s.[!j] <= '\x3f' do
    incr j
  done;
  if !j >= n then More
  else if not (is_final s.[!j]) then Done ([], !j)
  else
    let body = String.sub s i (!j - i) in
    let prefix, body =
      if body <> "" && String.contains "<=>?" body.[0] then
        (body.[0], String.sub body 1 (String.length body - 1))
      else ('\000', body)
    in
    if String.exists (fun c -> c >= '\x20' && c <= '\x2f') body then Done ([], !j + 1)
    else Done (csi ~prefix ~final:s.[!j] (params body), !j + 1)

let rec parse s i =
  let n = String.length s in
  match s.[i] with
  | '\027' ->
      if i + 1 >= n then More
      else
        begin match s.[i + 1] with
        | '[' -> ( match parse_csi s (i + 2) with More -> More | Done (e, j) -> Done (e, j))
        | 'O' ->
            if i + 2 >= n then More
            else Done ((match final_code s.[i + 2] with Some c -> [ press c ] | None -> []), i + 3)
        | '\027' -> Done ([ press Escape ], i + 1)
        | _ -> (
            match parse s (i + 1) with
            | More -> More
            | Done (evs, j) -> Done (List.map (with_mods alt) evs, j))
        end
  | c when Char.code c < 0x20 || c = '\x7f' -> Done ([ control (Char.code c) ], i + 1)
  | c when Char.code c < 0x80 -> Done ([ text_key (Char.code c) ], i + 1)
  | _ -> (
      match utf8 s i with
      | None -> More
      | Some (None, k) -> Done ([], i + k)
      | Some (Some cp, k) -> Done ([ text_key cp ], i + k))

let drain t =
  let acc = ref [] and stop = ref false in
  while (not !stop) && t.buf <> "" do
    match parse t.buf 0 with
    | More -> stop := true
    | Done (evs, k) ->
        acc := List.rev_append evs !acc;
        t.buf <- String.sub t.buf k (String.length t.buf - k)
  done;
  List.rev !acc

let feed t ~now data =
  t.buf <- t.buf ^ data;
  t.since <- now;
  drain t

let flush t ~now =
  let acc = ref [] in
  while t.buf <> "" && now -. t.since >= t.timeout do
    if t.buf.[0] = '\027' then acc := press Escape :: !acc;
    t.buf <- String.sub t.buf 1 (String.length t.buf - 1);
    acc := List.rev_append (drain t) !acc
  done;
  List.rev !acc

let deadline t = if t.buf = "" then None else Some (t.since +. t.timeout)
let pending t = String.length t.buf

let code_to_string = function
  | Char c when c > 0x20 && c < 0x7f -> Printf.sprintf "%c" (Char.chr c)
  | Char c -> Printf.sprintf "U+%04X" c
  | Enter -> "Enter"
  | Tab -> "Tab"
  | Backspace -> "Backspace"
  | Escape -> "Escape"
  | Up -> "Up"
  | Down -> "Down"
  | Left -> "Left"
  | Right -> "Right"
  | Home -> "Home"
  | End -> "End"
  | Insert -> "Insert"
  | Delete -> "Delete"
  | Page_up -> "PageUp"
  | Page_down -> "PageDown"
  | F n -> Printf.sprintf "F%d" n
  | Other n -> Printf.sprintf "key%d" n

let to_string = function
  | Key (kind, k) ->
      let mods =
        String.concat ""
          [
            (if has k.mods shift then "+shift" else "");
            (if has k.mods alt then "+alt" else "");
            (if has k.mods ctrl then "+ctrl" else "");
          ]
      in
      let opt name = function None -> "" | Some c -> Printf.sprintf " %s=U+%04X" name c in
      Printf.sprintf "%s %s%s%s%s%s"
        (match kind with Press -> "press" | Repeat -> "repeat" | Release -> "release")
        (code_to_string k.code) mods (opt "shifted" k.shifted) (opt "base" k.base)
        (if k.text = [] then ""
         else " text=" ^ String.concat "," (List.map (Printf.sprintf "U+%04X") k.text))
  | Text_only l -> "text " ^ String.concat "," (List.map (Printf.sprintf "U+%04X") l)
  | Kitty_flags f -> Printf.sprintf "kitty flags %d" f
  | Attributes l -> "attributes " ^ String.concat ";" (List.map string_of_int l)
  | Cursor { row; column } -> Printf.sprintf "cursor %d;%d" row column
