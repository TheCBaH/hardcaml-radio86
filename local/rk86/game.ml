(* The game capture sequence of a case that has a [response] (design 8): the program is entered by its
   launch keys, a first snapshot A is taken at the checkpoint, a gameplay key is pressed a time later, and a
   second snapshot B at the program's response. Each runner logs its marks in one clock domain of its own,
   in lines that start with g:

     gdomain master | cpu                   RTL master clocks, or MAME's CPU clocks
     gmark entry|launch_up|A|B|release <t>
     gmark ignored <n>                      the hits of the checkpoint that cannot be A
     gmark press <t> <key|none>
     ghit A|B <t>                           each fetch of the checkpoint or response, up to the one
                                            that is A or B
     ggrid A|B <field> <start> <end>        the first field that begins after the snapshot
     ginput <t> <keys|none>                  the keys held from <t> on, by name, joined by +

   The checks of this module are pure: the runners and the tests share them. *)

type domain = Master | Cpu
type stamp = { field : int; start : int; end_ : int }
type input = { at : int; held : string list }

type t = {
  domain : domain option;
  entry : int option;
  launch_up : int option;
  ignored : int option;
  a : int option;
  b : int option;
  press : (int * string option) option;
  release : int option;
  grid_a : stamp option;
  grid_b : stamp option;
  hits_a : int list;
  hits_b : int list;
  inputs : input list;  (** in order *)
}

let empty =
  {
    domain = None;
    entry = None;
    launch_up = None;
    ignored = None;
    a = None;
    b = None;
    press = None;
    release = None;
    grid_a = None;
    grid_b = None;
    hits_a = [];
    hits_b = [];
    inputs = [];
  }

let is_game_line l = String.length l > 1 && l.[0] = 'g' && l.[1] <> ' ' && String.contains l ' '
let keys_text = function [] -> "none" | l -> String.concat "+" l

(** The lines of a log, in the order they are written. *)
let lines g =
  let d =
    match g.domain with
    | Some Master -> [ "gdomain master" ]
    | Some Cpu -> [ "gdomain cpu" ]
    | None -> []
  in
  let mark name = function Some t -> [ Printf.sprintf "gmark %s %d" name t ] | None -> [] in
  let grid name = function
    | Some s -> [ Printf.sprintf "ggrid %s %d %d %d" name s.field s.start s.end_ ]
    | None -> []
  in
  d @ mark "entry" g.entry @ mark "launch_up" g.launch_up
  @ (match g.ignored with Some n -> [ Printf.sprintf "gmark ignored %d" n ] | None -> [])
  @ List.map (Printf.sprintf "ghit A %d") g.hits_a
  @ mark "A" g.a @ grid "A" g.grid_a
  @ (match g.press with
    | Some (t, k) -> [ Printf.sprintf "gmark press %d %s" t (Option.value k ~default:"none") ]
    | None -> [])
  @ List.map (Printf.sprintf "ghit B %d") g.hits_b
  @ mark "release" g.release @ mark "B" g.b @ grid "B" g.grid_b
  @ List.map (fun i -> Printf.sprintf "ginput %d %s" i.at (keys_text i.held)) g.inputs

let parse text =
  let int = int_of_string_opt in
  List.fold_left
    (fun g line ->
      match String.split_on_char ' ' (String.trim line) with
      | [ "gdomain"; "master" ] -> { g with domain = Some Master }
      | [ "gdomain"; "cpu" ] -> { g with domain = Some Cpu }
      | [ "gmark"; "ignored"; n ] -> { g with ignored = int n }
      | [ "gmark"; "press"; t; k ] -> (
          match int t with
          | Some t -> { g with press = Some (t, if k = "none" then None else Some k) }
          | None -> g)
      | [ "gmark"; name; t ] -> (
          match (name, int t) with
          | "entry", (Some _ as t) -> { g with entry = t }
          | "launch_up", (Some _ as t) -> { g with launch_up = t }
          | "A", (Some _ as t) -> { g with a = t }
          | "B", (Some _ as t) -> { g with b = t }
          | "release", (Some _ as t) -> { g with release = t }
          | _ -> g)
      | [ "ghit"; w; t ] -> (
          match (w, int t) with
          | "A", Some t -> { g with hits_a = g.hits_a @ [ t ] }
          | "B", Some t -> { g with hits_b = g.hits_b @ [ t ] }
          | _ -> g)
      | [ "ggrid"; w; f; s; e ] -> (
          match (int f, int s, int e) with
          | Some field, Some start, Some end_ -> (
              let stamp = Some { field; start; end_ } in
              match w with
              | "A" -> { g with grid_a = stamp }
              | "B" -> { g with grid_b = stamp }
              | _ -> g)
          | _ -> g)
      | [ "ginput"; t; keys ] -> (
          match int t with
          | Some at ->
              let held = if keys = "none" then [] else String.split_on_char '+' keys in
              { g with inputs = g.inputs @ [ { at; held } ] }
          | None -> g)
      | _ -> g)
    empty
    (List.filter is_game_line (String.split_on_char '\n' text))

(** {2 The selection of a snapshot} *)

(** The rule that picks a snapshot among the fetches of an address: the [n]th that is stamped strictly
    after [armed]. The hits that are not, between the start and [armed], are counted as ignored. A hit
    with no [armed] yet is before it. *)
module Selector = struct
  type t = { n : int; ignored : int; counted : int; selected : int option }

  let create ~n = { n; ignored = 0; counted = 0; selected = None }

  let hit t ~stamp ~armed =
    match (t.selected, armed) with
    | Some _, _ -> t
    | None, Some a when stamp > a ->
        let counted = t.counted + 1 in
        { t with counted; selected = (if counted = t.n then Some stamp else None) }
    | None, _ -> { t with ignored = t.ignored + 1 }

  let selected t = t.selected
  let ignored t = t.ignored

  (** The selection of a list of stamps, in order, against one [armed]. *)
  let of_stamps ~n ~armed stamps =
    List.fold_left (fun t stamp -> hit t ~stamp ~armed:(Some armed)) (create ~n) stamps
end

(** {2 The keys held} *)

(** The keys held at time [t]. *)
let held_at inputs t = List.fold_left (fun h i -> if i.at <= t then i.held else h) [] inputs

let changes inputs ~after ~until = List.filter (fun i -> i.at > after && i.at <= until) inputs

(** Every state in [[from, until]]: that at [from] and each change after it. *)
let states inputs ~from ~until =
  held_at inputs from :: List.map (fun i -> i.held) (changes inputs ~after:from ~until)

let key_text = function [] -> "none" | l -> String.concat "+" l
let ( let* ) = Result.bind
let ok b msg = if b then Ok () else Error msg
let need name = function Some v -> Ok v | None -> Error (Printf.sprintf "no %s mark" name)

(** The marks in order (U3, V1): [max entry launch_up < A < grid_A.start < grid_A.end < press < B <
    grid_B.start]. A missing or out-of-order mark is an error. *)
let order g =
  let* entry = need "entry" g.entry in
  let* up = need "launch_up" g.launch_up in
  let* a = need "A" g.a in
  let* ga = need "grid_A" g.grid_a in
  let* press, _ = need "press" g.press in
  let* b = need "B" g.b in
  let* gb = need "grid_B" g.grid_b in
  let armed = max entry up in
  let chain =
    [
      ("armed", armed);
      ("A", a);
      ("grid_A.start", ga.start);
      ("grid_A.end", ga.end_);
      ("press", press);
      ("B", b);
      ("grid_B.start", gb.start);
    ]
  in
  let rec go = function
    | (n1, t1) :: ((n2, t2) :: _ as rest) ->
        if t1 < t2 then go rest else Error (Printf.sprintf "%s %d is not before %s %d" n1 t1 n2 t2)
    | _ -> Ok ()
  in
  go chain

(** The keyboard state (U2, V2), from the inputs that were applied: nothing held at A and, for a
    [none] press, through B; for a key, nothing until the press, then exactly that key until B or its
    release, and nothing from the release to B. *)
let keyboard g =
  let* a = need "A" g.a in
  let* press, key = need "press" g.press in
  let* b = need "B" g.b in
  let* () = ok (held_at g.inputs a = []) "a key is held at A" in
  match key with
  | None ->
      ok
        (List.for_all (( = ) []) (states g.inputs ~from:a ~until:b))
        "a key is held between A and B of a press of none"
  | Some k ->
      let* release = need "release" g.release in
      let* () =
        ok
          (List.for_all (( = ) []) (states g.inputs ~from:a ~until:(press - 1)))
          "a key is held between A and the press"
      in
      let down = min b (release - 1) in
      let* () =
        ok
          (List.for_all (( = ) [ k ]) (states g.inputs ~from:press ~until:down))
          (Printf.sprintf "not exactly %s from the press to B or the release" k)
      in
      let* () =
        ok
          (release > b || List.for_all (( = ) []) (states g.inputs ~from:release ~until:b))
          (Printf.sprintf "a key is held from the release to B: %s" (key_text (held_at g.inputs b)))
      in
      ok
        (held_at g.inputs (release - 1) = [ k ] && held_at g.inputs release = [])
        "the release mark is not where the key changes"

(** The release (V2), apart from B: it exists, and [release - press] is the hold. In master clocks
    ({!Master}) exactly [hold] CPU clocks; in CPU clocks ({!Cpu}) at least [hold] and at most [hold] and
    [tolerance], the callback's granularity (a field). *)
let hold g ~hold ~tolerance =
  let* press, key = need "press" g.press in
  match key with
  | None -> ok (g.release = None) "a release of a press of none"
  | Some _ -> (
      let* release = need "release" g.release in
      let held = release - press in
      match g.domain with
      | Some Master ->
          let want = hold * Top.cpu_divide in
          ok (held = want) (Printf.sprintf "held %d master clocks, not %d" held want)
      | Some Cpu ->
          ok
            (held >= hold && held <= hold + tolerance)
            (Printf.sprintf "held %d CPU clocks, not %d to %d" held hold (hold + tolerance))
      | None -> Error "no clock domain")

(** The logged hits against the marks: A is the [hits]th after the arming and [ignored] counts those
    before; B is the [response]'s after the press (a hit at the press is not). *)
let selection g ~(case : Case.t) =
  let* entry = need "entry" g.entry in
  let* up = need "launch_up" g.launch_up in
  let* press, _ = need "press" g.press in
  let armed = max entry up in
  let sa = Selector.of_stamps ~n:case.hits ~armed g.hits_a in
  let* () =
    ok
      (Selector.selected sa = g.a)
      (Printf.sprintf "A is %s, the hits give %s"
         (Option.fold ~none:"missing" ~some:string_of_int g.a)
         (Option.fold ~none:"none" ~some:string_of_int (Selector.selected sa)))
  in
  let* () =
    ok
      (g.ignored = Some (Selector.ignored sa))
      (Printf.sprintf "ignored_hits is %s, the hits give %d"
         (Option.fold ~none:"missing" ~some:string_of_int g.ignored)
         (Selector.ignored sa))
  in
  match case.response with
  | None -> Ok ()
  | Some r ->
      let sb = Selector.of_stamps ~n:r.hit ~armed:press g.hits_b in
      ok
        (Selector.selected sb = g.b)
        (Printf.sprintf "B is %s, the hits give %s"
           (Option.fold ~none:"missing" ~some:string_of_int g.b)
           (Option.fold ~none:"none" ~some:string_of_int (Selector.selected sb)))

(** {2 The response} *)

let bytes_changed ~range:(first, last) a b =
  let n = ref 0 in
  for addr = first to last do
    if a.[addr] <> b.[addr] then incr n
  done;
  !n

(** What a single run's two snapshots say: [Ok n] bytes of the range changed ([0]: no response), or the
    capture is invalid. *)
let response ~(case : Case.t) ~a ~b =
  match case.response with
  | None -> Error "the case has no response"
  | Some r ->
      let size s = String.length s = Ram.words in
      let* () = ok (size a) "snapshot A is not 32 KiB" in
      let* () = ok (size b) "snapshot B is not 32 KiB" in
      Ok (bytes_changed ~range:r.range a b)

(** The checks of one run's log, by name. [tolerance] is the CPU clocks the hold may outlast the plan's in
    a log of CPU clocks: a field. *)
let checks ~case ~tolerance g =
  [
    ("game_marks_in_order", order g);
    ("game_keyboard_state", keyboard g);
    ("game_hold", hold g ~hold:Keyboard.hold ~tolerance);
    ("game_hits", selection g ~case);
  ]
