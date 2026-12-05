(* K4 stimulus schedule (i8080-stimulus v1): ready, hold, int and reset from a sample on, either an
   absolute sample [n] or anchored on a machine cycle [m<c>+<k>], the bytes successive INs read from a
   port ([io]) and the bytes interrupt-acknowledge cycles supply ([inta]). For a machine with a
   keyboard, [key <name> down|up @<when>]: how long a key is held is the distance of the two. The
   machine gives the names their meaning. *)

type signal = Ready | Hold | Int | Reset | Key of string
type at = Sample of int | Cycle of { cycle : int; offset : int }
type statement = { signal : signal; value : bool; at : at }

type t = {
  events : statement list;
  io : (int * int list) list;  (** port, bytes in the order they are read *)
  inta : int list;
}

let empty = { events = []; io = []; inta = [] }

let signal_name = function
  | Ready -> "ready"
  | Hold -> "hold"
  | Int -> "int"
  | Reset -> "reset"
  | Key name -> "key " ^ name

let default = function Ready -> true | Hold | Int | Key _ -> false | Reset -> true

let parse_at s =
  let n = String.length s in
  if n < 2 || s.[0] <> '@' then Error (Printf.sprintf "expected @<when>, got %S" s)
  else
    let w = String.sub s 1 (n - 1) in
    match int_of_string_opt w with
    | Some k when k >= 0 -> Ok (Sample k)
    | Some _ -> Error (Printf.sprintf "negative sample in %S" s)
    | None -> (
        match try Some (Scanf.sscanf w "m%d+%d%!" (fun c k -> (c, k))) with _ -> None with
        | Some (cycle, offset) when cycle >= 0 && offset >= 0 -> Ok (Cycle { cycle; offset })
        | _ -> Error (Printf.sprintf "bad <when> %S" s))

let parse_hex tok =
  match int_of_string_opt ("0x" ^ tok) with Some b when b >= 0 && b < 256 -> Some b | _ -> None

let parse text =
  let rec go (acc : t) = function
    | [] -> Ok { acc with events = List.rev acc.events; io = List.rev acc.io }
    | (lineno, raw) :: rest -> (
        let line =
          match String.index_opt raw '#' with Some i -> String.sub raw 0 i | None -> raw
        in
        let toks = List.filter (( <> ) "") (String.split_on_char ' ' (String.trim line)) in
        let fail fmt =
          Printf.ksprintf (fun m -> Error (Printf.sprintf "line %d: %s" lineno m)) fmt
        in
        let bytes l = List.map parse_hex l in
        match toks with
        | [] -> go acc rest
        | "io" :: port :: (_ :: _ as l) -> (
            match (parse_hex port, bytes l) with
            | Some p, bs when List.for_all Option.is_some bs ->
                go { acc with io = (p, List.filter_map Fun.id bs) :: acc.io } rest
            | _ -> fail "bad io statement")
        | "inta" :: (_ :: _ as l) ->
            let bs = bytes l in
            if List.for_all Option.is_some bs then
              go { acc with inta = acc.inta @ List.filter_map Fun.id bs } rest
            else fail "bad inta byte"
        | "key" :: rest_of_key -> (
            match rest_of_key with
            | [ name; (("down" | "up") as d); at ] -> (
                match parse_at at with
                | Error e -> fail "%s" e
                | Ok at ->
                    let s = { signal = Key name; value = d = "down"; at } in
                    go { acc with events = s :: acc.events } rest)
            | _ -> fail "a key statement is: key <name> down|up @<when>")
        | [ name; value; at ] -> (
            let signal =
              match name with
              | "ready" -> Some Ready
              | "hold" -> Some Hold
              | "int" -> Some Int
              | "reset" -> Some Reset
              | _ -> None
            in
            match (signal, value, parse_at at) with
            | None, _, _ -> fail "unsupported statement %S" name
            | _, _, Error e -> fail "%s" e
            | Some signal, ("0" | "1"), Ok at ->
                go { acc with events = { signal; value = value = "1"; at } :: acc.events } rest
            | _ -> fail "value %S is not 0 or 1" value)
        | name :: _ -> fail "unsupported statement %S" name)
  in
  go empty (List.mapi (fun i l -> (i + 1, l)) (String.split_on_char '\n' text))

(* The schedule as a run goes. A statement is resolved to a sample when that is known: an absolute one
   at the start, an anchored one when the SYNC of its cycle is seen. The value of a signal is the
   resolved statement with the latest sample at or before the current one; at equal samples the later
   one in the file. *)

(* keyed by sample, then position in the file *)
module Pending = Map.Make (struct
  type t = int * int

  let compare = compare
end)

(* the statements in effect for one signal, kept apart so that a new epoch can drop the anchored one *)
type levels = {
  mutable absolute : ((int * int) * bool) option;
  mutable anchored : ((int * int) * bool) option;
}

type run = {
  anchors : (int, int * int * statement) Hashtbl.t;  (** cycle: position, offset, statement *)
  mutable queue : statement Pending.t;
  levels : (signal, levels) Hashtbl.t;  (** of the signals the schedule names *)
}

let levels r signal =
  match Hashtbl.find_opt r.levels signal with
  | Some l -> l
  | None ->
      let l = { absolute = None; anchored = None } in
      Hashtbl.add r.levels signal l;
      l

let start (t : t) =
  let anchors = Hashtbl.create 16 and queue = ref Pending.empty in
  List.iteri
    (fun i s ->
      match s.at with
      | Sample k -> queue := Pending.add (k, i) s !queue
      | Cycle { cycle; offset } -> Hashtbl.add anchors cycle (i, offset, s))
    t.events;
  { anchors; queue = !queue; levels = Hashtbl.create 8 }

(* The SYNC of machine cycle [cycle] is in sample [n]. *)
let open_cycle r ~cycle ~n =
  List.iter
    (fun (i, offset, s) -> r.queue <- Pending.add (n + offset, i) s r.queue)
    (Hashtbl.find_all r.anchors cycle)

(* Cycles are numbered from 0 again (RESET, the preamble handover): what was resolved against the old
   numbers is forgotten, in the queue and in effect. *)
let new_epoch r =
  r.queue <-
    Pending.filter (fun _ s -> match s.at with Sample _ -> true | Cycle _ -> false) r.queue;
  Hashtbl.iter (fun _ l -> l.anchored <- None) r.levels

(* The value in sample [n]; [n] does not decrease from call to call. *)
let rec value r ~n signal =
  match Pending.min_binding_opt r.queue with
  | Some (((k, _) as key), s) when k <= n ->
      r.queue <- Pending.remove key r.queue;
      let l = levels r s.signal in
      (match s.at with
      | Sample _ -> l.absolute <- Some (key, s.value)
      | Cycle _ -> l.anchored <- Some (key, s.value));
      value r ~n signal
  | _ -> (
      let l = levels r signal in
      match (l.absolute, l.anchored) with
      | None, None -> default signal
      | Some (_, v), None | None, Some (_, v) -> v
      | Some (a, v), Some (b, w) -> if a > b then v else w)
