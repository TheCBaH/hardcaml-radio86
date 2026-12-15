module P = Term_parser

type command = Quit | Reset | Load | Speed | Save | Policy
type config = { clear : P.code; ruslat : P.code }

let default = { clear = F 6; ruslat = F 7 }

(* The monitor decodes lines 2 to 7 of the matrix by position: 20h + 8 * line + row. With SS the
   digits and punctuation of lines 2 and 3 change their 10h bit, and a letter becomes Cyrillic, so
   Latin text takes SS only for these: *)
let plain_keys = "0123456789:;,-./@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^"
let punctuation_keys = "0123456789:;,-./"
let shifted_chars = " !\"#$%&'()*+<=>?"

let key_of_char c =
  if c = 0x20 then Some (Inject.key "space")
  else if c < 0x21 || c > 0x7e then None
  else
    let ch = Char.chr c in
    let up = Char.uppercase_ascii ch in
    if String.contains plain_keys up then Some (Inject.key (String.make 1 up))
    else
      match String.index_opt shifted_chars ch with
      | Some i when i > 0 -> Some (Inject.key ~shift:true (String.make 1 punctuation_keys.[i]))
      | _ -> None

let printable =
  List.filter_map
    (fun c -> Option.map (fun k -> (c, k)) (key_of_char c))
    (List.init 95 (fun i -> 0x20 + i))

let control =
  [
    ("home", 0x0c);
    ("clear", 0x1f);
    ("esc", 0x1b);
    ("f1", 0x00);
    ("f2", 0x01);
    ("f3", 0x02);
    ("f4", 0x03);
    ("f5", 0x04);
    ("tab", 0x09);
    ("lf", 0x0a);
    ("enter", 0x0d);
    ("bksp", 0x7f);
    ("left", 0x08);
    ("up", 0x19);
    ("right", 0x18);
    ("down", 0x1a);
  ]

type out = Request of Inject.request | Command of command | Cancelled | Unsupported of string

(* what the terminal's key stands for, before the modifiers of the character keys *)
let fixed config (code : P.code) =
  if code = config.clear then Some "clear"
  else if code = config.ruslat then Some "ruslat"
  else
    match code with
    | Enter -> Some "enter"
    | Tab -> Some "tab"
    | Backspace -> Some "bksp"
    | Escape -> Some "esc"
    | Up -> Some "up"
    | Down -> Some "down"
    | Left -> Some "left"
    | Right -> Some "right"
    | Home -> Some "home"
    | F n when n >= 1 && n <= 5 -> Some (Printf.sprintf "f%d" n)
    | _ -> None

let ctrl_of_char c =
  if c >= 0x80 then None
  else
    let up = Char.uppercase_ascii (Char.chr c) in
    if up = 'J' then Some (Inject.key "lf")
    else if up >= '@' && up <= '^' then Some (Inject.key ~ctrl:true (String.make 1 up))
    else None

type mapped = Rk of Inject.key | Chars of int list | Nothing

(* the character of the event: its text, else the shifted key, else the key as it is *)
let map config (k : P.key) =
  let ctrl = P.has k.mods P.ctrl and shift = P.has k.mods P.shift in
  if P.has k.mods P.alt then Nothing
  else
    match (fixed config k.code, k.code) with
    | Some name, _ -> Rk (Inject.key name)
    | None, Char c when ctrl -> ( match ctrl_of_char c with Some key -> Rk key | None -> Nothing)
    | None, Char c -> (
        match (k.text, k.shifted) with
        | _ :: _, _ -> Chars k.text
        | [], Some s when shift -> Chars [ s ]
        | [], _ -> (
            match key_of_char c with
            | Some key -> Rk { key with shift = key.shift || shift }
            | None -> Nothing))
    | None, _ -> Nothing

type t = { config : config; releases : bool; prefix : bool; held : (P.code * Inject.key) list }

let create ?(config = default) ~releases () = { config; releases; prefix = false; held = [] }
let prefix t = t.prefix
let held t = List.map snd t.held

let is_prefix (k : P.key) =
  k.code = Char (Char.code ']') && P.has k.mods P.ctrl && not (P.has k.mods P.alt)

let command_of = function
  | 'q' -> Some Quit
  | 'r' -> Some Reset
  | 'l' -> Some Load
  | 's' -> Some Speed
  | 'w' -> Some Save
  | 'g' -> Some Policy
  | _ -> None

let taps cps =
  List.map
    (fun c ->
      match key_of_char c with
      | Some k -> Request (Tap k)
      | None -> Unsupported (Printf.sprintf "U+%04X" c))
    cps

let press t kind (k : P.key) =
  let unsupported () = (t, [ Unsupported (P.to_string (P.Key (kind, k))) ]) in
  let down key =
    if t.releases then
      ({ t with held = (k.code, key) :: List.remove_assoc k.code t.held }, [ Request (Press key) ])
    else (t, [ Request (Tap key) ])
  in
  match (k.code, map t.config k) with
  | Other _, _ -> (t, [])
  | _, (Nothing | Chars []) -> unsupported ()
  | _, Chars (_ :: _ :: _ as cps) -> (t, taps cps)
  | _, Chars [ c ] -> ( match key_of_char c with Some key -> down key | None -> unsupported ())
  | _, Rk key -> down key

let release t (k : P.key) =
  match List.assoc_opt k.code t.held with
  | Some key -> ({ t with held = List.remove_assoc k.code t.held }, [ Request (Release key) ])
  | None -> (t, [])

let feed t (ev : P.event) =
  match ev with
  | Key (Release, k) -> release t k
  | Key (((Press | Repeat) as kind), k) -> (
      match (is_prefix k, t.prefix) with
      | true, false -> ((if kind = Press then { t with prefix = true } else t), [])
      | true, true -> if kind = Repeat then (t, []) else press { t with prefix = false } kind k
      | false, true -> (
          match k.code with
          | Other _ -> (t, [])
          | Char c when c < 0x80 -> (
              match command_of (Char.lowercase_ascii (Char.chr c)) with
              | Some cmd -> ({ t with prefix = false }, [ Command cmd ])
              | None -> ({ t with prefix = false }, [ Cancelled ]))
          | _ -> ({ t with prefix = false }, [ Cancelled ]))
      | false, false -> press t kind k)
  | Text_only cps -> (t, taps cps)
  | Kitty_flags _ | Attributes _ | Cursor _ -> (t, [])
