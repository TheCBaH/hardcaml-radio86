module Clock = Rk86_clock
module Inject = Rk86_console_core.Inject
module Samples = Rk86_stream.Samples

let version = "rk86-web/1"

type to_worker =
  | Hello of { version : string }
  | Key of { id : int; down : bool; code : string; key : string; shift : bool; ctrl : bool }
  | Blur of { id : int }
  | Type of { id : int; text : string }
  | Reset of { id : int }
  | Load of { id : int; tape : string }
  | Set_policy of Inject.policy
  | Speed of [ `Max | `Real ]
  | Export of { id : int }

type from_worker =
  | Ready of { version : string; build : string; backend : string }
  | Ack of { id : int; queued : bool }
  | Frame of {
      clock : Clock.t;
      rows : int;
      columns : int;
      codes : Bytes.t;
      attrs : Bytes.t;
      cursor : (int * int) option;
    }
  | Status of {
      cycle : Clock.t;
      rate : float;
      tier : Samples.tier;
      policy : Inject.policy;
      state : [ `Running | `Paused | `Switching of float | `Stepping ];
    }
  | Glyphs of Glyph_atlas.t
  | Note of string
  | Bundle of { name : string; bytes : Bytes.t }
  | Error of string

let frame ~clock (cells : Rk86_console_core.Cells.t) =
  let codes, attrs = Cells_log.pack cells in
  Frame { clock; rows = cells.rows; columns = cells.columns; codes; attrs; cursor = cells.cursor }

let policies = [ ("monitor", Inject.Monitor); ("game", Inject.Game) ]
let speeds = [ ("max", `Max); ("100", `Real) ]
let tiers = [ ("full", Samples.Full); ("console", Samples.Console) ]
let name_of names v = Wire.String (fst (List.find (fun (_, v') -> v' = v) names))
let one_of names w = Option.bind (Wire.string w) (fun s -> List.assoc_opt s names)
let message kind fields = Wire.Object (("type", String kind) :: fields)
let id n = ("id", Wire.Int n)

let to_worker_wire = function
  | Hello { version } -> message "hello" [ ("version", String version) ]
  | Key { id = n; down; code; key; shift; ctrl } ->
      message "key"
        [
          id n;
          ("down", Bool down);
          ("code", String code);
          ("key", String key);
          ("shift", Bool shift);
          ("ctrl", Bool ctrl);
        ]
  | Blur { id = n } -> message "blur" [ id n ]
  | Type { id = n; text } -> message "type" [ id n; ("text", String text) ]
  | Reset { id = n } -> message "reset" [ id n ]
  | Load { id = n; tape } -> message "load" [ id n; ("tape", String tape) ]
  | Set_policy p -> message "policy" [ ("policy", name_of policies p) ]
  | Speed s -> message "speed" [ ("speed", name_of speeds s) ]
  | Export { id = n } -> message "export" [ id n ]

let from_worker_wire = function
  | Ready { version; build; backend } ->
      message "ready"
        [ ("version", String version); ("build", String build); ("backend", String backend) ]
  | Ack { id = n; queued } -> message "ack" [ id n; ("queued", Bool queued) ]
  | Frame { clock; rows; columns; codes; attrs; cursor } ->
      message "frame"
        [
          ("clock", String (Clock.to_string clock));
          ("rows", Int rows);
          ("columns", Int columns);
          ("codes", Bytes codes);
          ("attrs", Bytes attrs);
          ("cursor", match cursor with Some (r, c) -> List [ Int r; Int c ] | None -> Null);
        ]
  | Status { cycle; rate; tier; policy; state } ->
      let state : (string * Wire.t) list =
        match state with
        | `Running -> [ ("state", String "running") ]
        | `Paused -> [ ("state", String "paused") ]
        | `Stepping -> [ ("state", String "stepping") ]
        | `Switching done_ -> [ ("state", String "switching"); ("progress", Float done_) ]
      in
      message "status"
        ([
           ("cycle", Wire.String (Clock.to_string cycle));
           ("rate", Float rate);
           ("tier", name_of tiers tier);
           ("policy", name_of policies policy);
         ]
        @ state)
  | Glyphs atlas ->
      let glyphs : string * Wire.t =
        match atlas with
        | Font rows -> ("rows", Bytes rows)
        | Unicode chars -> ("chars", List (List.map (fun c -> Wire.Int c) (Array.to_list chars)))
      in
      message "glyphs"
        [
          ("width", Int Glyph_atlas.width);
          ("lines", Int Glyph_atlas.lines);
          ("underline", Int Glyph_atlas.underline);
          glyphs;
        ]
  | Note text -> message "note" [ ("text", String text) ]
  | Bundle { name; bytes } -> message "bundle" [ ("name", String name); ("bytes", Bytes bytes) ]
  | Error text -> message "error" [ ("text", String text) ]

let ( let* ) = Result.bind

(* the field [name] of [w], as [decode] reads it *)
let get w name decode =
  match Wire.field name w with
  | None -> Result.error ("no " ^ name)
  | Some v -> Option.to_result ~none:("bad " ^ name) (decode v)

let kind w = get w "type" Wire.string

let glyphs w : Glyph_atlas.t option =
  let code_points l =
    let ints = List.filter_map Wire.int l in
    if List.length ints = 128 && List.length l = 128 then
      Some (Glyph_atlas.Unicode (Array.of_list ints))
    else None
  in
  match (Wire.field "rows" w, Wire.field "chars" w) with
  | Some (Bytes rows), None when Bytes.length rows = 128 * Glyph_atlas.lines -> Some (Font rows)
  | None, Some (List chars) -> code_points chars
  | _ -> None

let to_worker_of_wire w =
  let int = get w "id" Wire.int in
  let* kind = kind w in
  match kind with
  | "hello" ->
      let* version = get w "version" Wire.string in
      Ok (Hello { version })
  | "key" ->
      let* id = int in
      let* down = get w "down" Wire.bool in
      let* code = get w "code" Wire.string in
      let* key = get w "key" Wire.string in
      let* shift = get w "shift" Wire.bool in
      let* ctrl = get w "ctrl" Wire.bool in
      Ok (Key { id; down; code; key; shift; ctrl })
  | "blur" ->
      let* id = int in
      Ok (Blur { id })
  | "type" ->
      let* id = int in
      let* text = get w "text" Wire.string in
      Ok (Type { id; text })
  | "reset" ->
      let* id = int in
      Ok (Reset { id })
  | "load" ->
      let* id = int in
      let* tape = get w "tape" Wire.string in
      Ok (Load { id; tape })
  | "policy" ->
      let* p = get w "policy" (one_of policies) in
      Ok (Set_policy p)
  | "speed" ->
      let* s = get w "speed" (one_of speeds) in
      Ok (Speed s)
  | "export" ->
      let* id = int in
      Ok (Export { id })
  | k -> Result.error ("unknown message " ^ k)

let clock w = Option.bind (Wire.string w) Clock.of_string

let cursor = function
  | Wire.Null -> Some None
  | List [ r; c ] -> (
      match (Wire.int r, Wire.int c) with Some r, Some c -> Some (Some (r, c)) | _ -> None)
  | _ -> None

let from_worker_of_wire w =
  let* kind = kind w in
  match kind with
  | "ready" ->
      let* version = get w "version" Wire.string in
      let* build = get w "build" Wire.string in
      let* backend = get w "backend" Wire.string in
      Ok (Ready { version; build; backend })
  | "ack" ->
      let* id = get w "id" Wire.int in
      let* queued = get w "queued" Wire.bool in
      Ok (Ack { id; queued })
  | "frame" ->
      let* clock = get w "clock" clock in
      let* rows = get w "rows" Wire.int in
      let* columns = get w "columns" Wire.int in
      let* codes = get w "codes" Wire.bytes in
      let* attrs = get w "attrs" Wire.bytes in
      let* cursor = get w "cursor" cursor in
      let cells = rows * columns in
      if Bytes.length codes <> cells || Bytes.length attrs <> cells then
        Result.error "bad cell count"
      else Ok (Frame { clock; rows; columns; codes; attrs; cursor })
  | "status" ->
      let* cycle = get w "cycle" clock in
      let* rate = get w "rate" Wire.float in
      let* tier = get w "tier" (one_of tiers) in
      let* policy = get w "policy" (one_of policies) in
      let* state = get w "state" Wire.string in
      let* state =
        match state with
        | "running" -> Ok `Running
        | "paused" -> Ok `Paused
        | "stepping" -> Ok `Stepping
        | "switching" ->
            let* done_ = get w "progress" Wire.float in
            Ok (`Switching done_)
        | _ -> Result.error "bad state"
      in
      Ok (Status { cycle; rate; tier; policy; state })
  | "glyphs" ->
      let* atlas = Option.to_result ~none:"bad glyphs" (glyphs w) in
      Ok (Glyphs atlas)
  | "note" ->
      let* text = get w "text" Wire.string in
      Ok (Note text)
  | "bundle" ->
      let* name = get w "name" Wire.string in
      let* bytes = get w "bytes" Wire.bytes in
      Ok (Bundle { name; bytes })
  | "error" ->
      let* text = get w "text" Wire.string in
      Ok (Error text)
  | k -> Result.error ("unknown message " ^ k)
