module P = Term.Parser

type t = string
type result = Editing of t | Done of t | Cancelled

let add t cps =
  let b = Buffer.create 32 in
  Buffer.add_string b t;
  List.iter
    (fun c -> if Uchar.is_valid c then Buffer.add_utf_8_uchar b (Uchar.of_int c))
    (List.filter (fun c -> c >= 0x20 && c <> 0x7f) cps);
  Buffer.contents b

(* without the last UTF-8 character *)
let drop t =
  let rec start i = if i > 0 && Char.code t.[i] land 0xc0 = 0x80 then start (i - 1) else i in
  if t = "" then t else String.sub t 0 (start (String.length t - 1))

let feed t (ev : P.event) =
  match ev with
  | Text_only cps -> Editing (add t cps)
  | Key (Release, _) -> Editing t
  | Key ((Press | Repeat), k) -> (
      let ctrl = P.has k.mods P.ctrl in
      match k.code with
      | Enter -> if t = "" then Cancelled else Done t
      | Escape -> Cancelled
      | Backspace -> Editing (drop t)
      | Char c when ctrl -> if c = Char.code 'u' || c = Char.code 'U' then Editing "" else Editing t
      | Char c when not (P.has k.mods P.alt) -> (
          match (k.text, k.shifted) with
          | _ :: _, _ -> Editing (add t k.text)
          | [], Some s when P.has k.mods P.shift -> Editing (add t [ s ])
          | [], _ -> Editing (add t [ c ]))
      | _ -> Editing t)
  | Kitty_flags _ | Attributes _ | Cursor _ -> Editing t
