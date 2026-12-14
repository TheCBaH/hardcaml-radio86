module Clock = Rk86_clock

type action =
  | Keys of { keys : int64; modifiers : int }
  | Reset
  | Load of { sha256 : string; entry : int }
  | Stop
  | Checkpoint of string

let format = "rk86-session/1"
let reset_clocks = Rk86_spec.Reset.clocks
let load_clocks = Rk86_spec.Ram.words
let digest = I8080_core.Sha256.hex

module Schedule = struct
  type t = { start : Clock.t; release : Clock.t; at : Clock.t; acted : Clock.t option }

  let initial =
    { start = Clock.zero; release = Clock.of_int reset_clocks; at = Clock.zero; acted = None }

  let release action ~at =
    match action with
    | Reset -> Some (Clock.add_int at reset_clocks)
    | Load _ -> Some (Clock.add_int at (load_clocks + reset_clocks))
    | Keys _ | Stop | Checkpoint _ -> None

  let admit t ~at action =
    let clock = Clock.to_string at in
    let window () =
      Printf.sprintf "RESET window [%s, %s]" (Clock.to_string t.start) (Clock.to_string t.release)
    in
    let acted = Option.fold t.acted ~none:false ~some:(Clock.equal at) in
    if Clock.O.(at < t.at) then
      Error
        (Printf.sprintf "clock %s is before the clock %s of the line before" clock
           (Clock.to_string t.at))
    else
      match action with
      | Keys _ ->
          if Clock.O.(at <= t.release) then
            Error (Printf.sprintf "keys at %s inside the %s" clock (window ()))
          else Ok { t with at; acted = Some at }
      | Reset | Load _ -> (
          if Clock.O.(at <= t.release) then
            Error (Printf.sprintf "reset or load at %s inside the %s" clock (window ()))
          else if acted then Error (Printf.sprintf "reset or load at %s, the clock of keys" clock)
          else
            match release action ~at with
            | release -> Ok { start = at; release = Option.get release; at; acted = Some at }
            | exception Invalid_argument _ ->
                Error (Printf.sprintf "reset or load at %s ends past the clock's range" clock))
      | Stop ->
          if acted then Error (Printf.sprintf "stop at %s, the clock of an action" clock)
          else Ok { t with at }
      | Checkpoint _ -> Ok { t with at }
end

type header = { image : string; rom : string; policy : string }

(* PROVENANCE.md *)
let rom_identity =
  Printf.sprintf "emu80v4 6b19c0d monitor-sha1 %s font-sha1 %s" Rk86_spec.Rom_digests.monitor_sha1
    Rk86_spec.Rom_digests.font_sha1

type line = { cycle : Clock.t; action : action }
type t = { header : header; lines : line list }

let text_of_line { cycle; action } =
  let words =
    match action with
    | Keys { keys; modifiers } -> Printf.sprintf "keys %016Lx %x" keys modifiers
    | Reset -> "reset"
    | Load { sha256; entry } -> Printf.sprintf "load %s %x" sha256 entry
    | Stop -> "stop"
    | Checkpoint name -> "checkpoint " ^ name
  in
  Clock.to_string cycle ^ " " ^ words

let print t =
  String.concat "\n"
    ([ format; "image " ^ t.header.image; "rom " ^ t.header.rom; "policy " ^ t.header.policy ]
    @ List.map text_of_line t.lines @ [ "" ])

let is_hex s = s <> "" && String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) s
let is_digest s = String.length s = 64 && is_hex s

let is_word s =
  s <> ""
  && String.for_all
       (function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '.' -> true | _ -> false)
       s

let hex ~digits s =
  if is_hex s && String.length s <= digits then Some (Int64.of_string ("0x" ^ s)) else None

let ( let* ) = Result.bind

let action_of_words = function
  | [ "keys"; keys; modifiers ] -> (
      match (hex ~digits:16 keys, hex ~digits:1 modifiers) with
      | Some keys, Some m when Int64.compare m 7L <= 0 ->
          Ok (Keys { keys; modifiers = Int64.to_int m })
      | _ -> Error "keys takes 16 hex digits at most and modifiers 0 to 7")
  | [ "reset" ] -> Ok Reset
  | [ "load"; sha256; entry ] -> (
      match hex ~digits:4 entry with
      | Some e when is_digest sha256 -> Ok (Load { sha256; entry = Int64.to_int e })
      | _ -> Error "load takes a SHA-256 and an entry of four hex digits at most")
  | [ "stop" ] -> Ok Stop
  | [ "checkpoint"; name ] when is_word name -> Ok (Checkpoint name)
  | [ "checkpoint"; _ ] -> Error "a checkpoint name is letters, digits, _ - and ."
  | (("keys" | "reset" | "load" | "stop" | "checkpoint") as w) :: _ ->
      Error (Printf.sprintf "wrong arguments of %s" w)
  | w :: _ -> Error (Printf.sprintf "unknown line %S" w)
  | [] -> Error "empty line"

let parse text =
  let lines = String.split_on_char '\n' text in
  let lines = match List.rev lines with "" :: rest -> List.rev rest | _ -> lines in
  let fail n fmt = Printf.ksprintf (fun s -> Error (Printf.sprintf "line %d: %s" n s)) fmt in
  let field n name line =
    match String.split_on_char ' ' line with
    | w :: rest when w = name && rest <> [] && List.for_all (fun s -> s <> "") rest ->
        Ok (String.concat " " rest)
    | _ -> fail n "expected %S and a value" name
  in
  match lines with
  | f :: image :: rom :: policy :: body ->
      if f <> format then fail 1 "format %S, not %S" f format
      else
        let* image = field 2 "image" image in
        let* () = if is_digest image then Ok () else fail 2 "not a SHA-256: %S" image in
        let* rom = field 3 "rom" rom in
        let* policy = field 4 "policy" policy in
        let* () = if is_word policy then Ok () else fail 4 "the policy is one word" in
        let rec go n schedule stopped acc = function
          | [] -> Ok (List.rev acc)
          | _ when stopped -> fail n "a line after stop"
          | l :: rest -> (
              match String.split_on_char ' ' l with
              | c :: words -> (
                  match Clock.of_string c with
                  | None -> fail n "no clock at the start of %S" l
                  | Some cycle -> (
                      match action_of_words words with
                      | Error m -> fail n "%s" m
                      | Ok action -> (
                          match Schedule.admit schedule ~at:cycle action with
                          | Error m -> fail n "%s" m
                          | Ok schedule ->
                              go (n + 1) schedule (action = Stop) ({ cycle; action } :: acc) rest)))
              | [] -> fail n "empty line")
        in
        let* lines = go 5 Schedule.initial false [] body in
        Ok { header = { image; rom; policy }; lines }
  | _ -> Error "the header is incomplete"

let digests t =
  let loads =
    List.filter_map (function { action = Load l; _ } -> Some l.sha256 | _ -> None) t.lines
  in
  List.sort_uniq compare (t.header.image :: loads)
