module Clock = Rk86_clock
module Inject = Rk86_console_core.Inject
module Samples = Rk86_stream.Samples
module Stop = Rk86_session.Stop
module Decode = Rk86_session.Decode
module Loop = Rk86_console_core.Loop
module Regs = I8080_core.Regs

let version = "rk86-web/1"

type step_kind = Debug.step_kind = Tstate | Instr | Frame
type view = Loop.mem_view = Physical | Cpu

type stop_report = Debug.stop_report =
  | Target of Stop.t
  | Interrupted of { target : step_kind option; by : Stop.t }
  | Exhausted of { budget : int }
  | Paused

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
  | Debug of bool
  | Pause
  | Run of { budget : int option }
  | Step of { kind : step_kind; budget : int option }
  | Break of { addr : int; on : bool }
  | Mem of { addr : int; len : int; view : view }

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
      state : [ `Running | `Paused | `Switching of float | `Stepping | `Failed ];
    }
  | Glyphs of Glyph_atlas.t
  | Note of string
  | Bundle of { name : string; bytes : Bytes.t }
  | Debug_state of {
      snapshot : Decode.snapshot option;
      trail : string list;
      events : string list;
      report : stop_report option;
      clock : Clock.t;
    }
  | Mem_data of { addr : int; view : view; bytes : Bytes.t; tags : Bytes.t }
  | Error of string

let frame ~clock (cells : Rk86_console_core.Cells.t) =
  let codes, attrs = Cells_log.pack cells in
  Frame { clock; rows = cells.rows; columns = cells.columns; codes; attrs; cursor = cells.cursor }

let policies = [ ("monitor", Inject.Monitor); ("game", Inject.Game) ]
let speeds = [ ("max", `Max); ("100", `Real) ]
let tiers = [ ("full", Samples.Full); ("console", Samples.Console) ]
let step_kinds = [ ("tstate", Tstate); ("instr", Instr); ("frame", Frame) ]
let views = [ ("physical", Physical); ("cpu", Cpu) ]
let name_of names v = Wire.String (fst (List.find (fun (_, v') -> v' = v) names))
let one_of names w = Option.bind (Wire.string w) (fun s -> List.assoc_opt s names)
let message kind fields = Wire.Object (("type", String kind) :: fields)
let id n = ("id", Wire.Int n)
let budget_field b = ("budget", match b with Some n -> Wire.Int n | None -> Wire.Null)
let option_int = function Some n -> Wire.Int n | None -> Wire.Null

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
  | Debug on -> message "debug" [ ("on", Bool on) ]
  | Pause -> message "pause" []
  | Run { budget } -> message "run" [ budget_field budget ]
  | Step { kind; budget } ->
      message "step" [ ("kind", name_of step_kinds kind); budget_field budget ]
  | Break { addr; on } -> message "break" [ ("addr", Int addr); ("on", Bool on) ]
  | Mem { addr; len; view } ->
      message "mem" [ ("addr", Int addr); ("len", Int len); ("view", name_of views view) ]

let snapshot_wire (s : Decode.snapshot) =
  let regs = List.map (fun n -> (n, option_int (Regs.get s.regs n))) Regs.names in
  Wire.Object
    [
      ("regs", Object regs);
      ("pc", Int s.pc);
      ("raw_pc", option_int s.raw_pc);
      ("cycle", String (Clock.to_string s.cycle));
      ("epoch", Int s.epoch);
    ]

let report_wire = function
  | Target s -> Wire.Object [ ("kind", String "target"); ("stops", Int (Stop.to_int s)) ]
  | Interrupted { target; by } ->
      let target = match target with Some k -> name_of step_kinds k | None -> Wire.Null in
      Wire.Object
        [ ("kind", String "interrupted"); ("target", target); ("by", Int (Stop.to_int by)) ]
  | Exhausted { budget } -> Wire.Object [ ("kind", String "exhausted"); ("budget", Int budget) ]
  | Paused -> Wire.Object [ ("kind", String "paused") ]

let mem_data ~addr ~view (cells : Loop.mem_byte array) =
  let n = Array.length cells in
  let bytes = Bytes.make n '\000' and tags = Bytes.make n '\000' in
  Array.iteri
    (fun i -> function
      | Loop.Byte b -> Bytes.set bytes i (Char.chr (b land 0xff))
      | Io -> Bytes.set tags i '\001'
      | Unavailable -> Bytes.set tags i '\002')
    cells;
  Mem_data { addr; view; bytes; tags }

let mem_bytes ~bytes ~tags =
  if Bytes.length bytes <> Bytes.length tags then invalid_arg "Protocol.mem_bytes: lengths";
  Array.init (Bytes.length tags) (fun i ->
      match Bytes.get tags i with
      | '\000' -> Loop.Byte (Char.code (Bytes.get bytes i))
      | '\001' -> Io
      | '\002' -> Unavailable
      | _ -> invalid_arg "Protocol.mem_bytes: tag")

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
        | `Failed -> [ ("state", String "failed") ]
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
  | Debug_state { snapshot; trail; events; report; clock } ->
      let strings l = Wire.List (List.map (fun t -> Wire.String t) l) in
      message "debug_state"
        [
          ("snapshot", match snapshot with Some s -> snapshot_wire s | None -> Null);
          ("trail", strings trail);
          ("events", strings events);
          ("report", match report with Some r -> report_wire r | None -> Null);
          ("clock", String (Clock.to_string clock));
        ]
  | Mem_data { addr; view; bytes; tags } ->
      message "mem_data"
        [
          ("addr", Int addr);
          ("view", name_of views view);
          ("bytes", Bytes bytes);
          ("tags", Bytes tags);
        ]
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

(* an absent or null budget is none, else a count of clocks *)
let budget w =
  match Wire.field "budget" w with
  | None | Some Null -> Ok None
  | Some v -> (
      match Wire.int v with Some n when n >= 1 -> Ok (Some n) | _ -> Result.error "bad budget")

let in_range lo hi n = if n >= lo && n <= hi then Ok n else Result.error "out of range"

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
  | "debug" ->
      let* on = get w "on" Wire.bool in
      Ok (Debug on)
  | "pause" -> Ok Pause
  | "run" ->
      let* budget = budget w in
      Ok (Run { budget })
  | "step" ->
      let* kind = get w "kind" (one_of step_kinds) in
      let* budget = budget w in
      Ok (Step { kind; budget })
  | "break" ->
      let* addr = get w "addr" Wire.int in
      let* addr = Result.map_error (fun _ -> "bad addr") (in_range 0 0xffff addr) in
      let* on = get w "on" Wire.bool in
      Ok (Break { addr; on })
  | "mem" ->
      let* addr = get w "addr" Wire.int in
      let* len = get w "len" Wire.int in
      let* view = get w "view" (one_of views) in
      if addr < 0 || len < 1 || addr + len > 0x10000 then Result.error "bad range"
      else Ok (Mem { addr; len; view })
  | k -> Result.error ("unknown message " ^ k)

let clock w = Option.bind (Wire.string w) Clock.of_string

let cursor = function
  | Wire.Null -> Some None
  | List [ r; c ] -> (
      match (Wire.int r, Wire.int c) with Some r, Some c -> Some (Some (r, c)) | _ -> None)
  | _ -> None

let regs w : Regs.t option =
  let reg name =
    match Wire.field name w with
    | Some Null -> Some None
    | Some v -> Option.map Option.some (Wire.int v)
    | None -> None
  in
  let ( let* ) = Option.bind in
  let* a = reg "a" in
  let* b = reg "b" in
  let* c = reg "c" in
  let* d = reg "d" in
  let* e = reg "e" in
  let* h = reg "h" in
  let* l = reg "l" in
  let* f = reg "f" in
  let* sp = reg "sp" in
  let* pc = reg "pc" in
  Some { Regs.a; b; c; d; e; h; l; f; sp; pc }

let option_field w name decode =
  match Wire.field name w with
  | Some Null -> Some None
  | Some v -> Option.map Option.some (decode v)
  | None -> None

let snapshot w : Decode.snapshot option =
  let ( let* ) = Option.bind in
  let* regs = Option.bind (Wire.field "regs" w) regs in
  let* pc = Option.bind (Wire.field "pc" w) Wire.int in
  let* raw_pc = option_field w "raw_pc" Wire.int in
  let* cycle = Option.bind (Wire.field "cycle" w) clock in
  let* epoch = Option.bind (Wire.field "epoch" w) Wire.int in
  Some { Decode.regs; pc; raw_pc; cycle; epoch }

let stops w =
  match Wire.int w with
  | Some n -> ( try Some (Stop.of_int n) with Invalid_argument _ -> None)
  | None -> None

let report w : stop_report option =
  let ( let* ) = Option.bind in
  let* kind = Option.bind (Wire.field "kind" w) Wire.string in
  match kind with
  | "target" ->
      let* s = Option.bind (Wire.field "stops" w) stops in
      Some (Target s)
  | "interrupted" ->
      let* target = option_field w "target" (one_of step_kinds) in
      let* by = Option.bind (Wire.field "by" w) stops in
      Some (Interrupted { target; by })
  | "exhausted" ->
      let* budget = Option.bind (Wire.field "budget" w) Wire.int in
      Some (Exhausted { budget })
  | "paused" -> Some Paused
  | _ -> None

let strings w =
  let ( let* ) = Option.bind in
  let* l = Wire.list w in
  let ss = List.filter_map Wire.string l in
  if List.length ss = List.length l then Some ss else None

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
        | "failed" -> Ok `Failed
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
  | "debug_state" ->
      let* snapshot =
        get w "snapshot" (fun v ->
            if v = Wire.Null then Some None else Option.map Option.some (snapshot v))
      in
      let* trail = get w "trail" strings in
      let* events = get w "events" strings in
      let* report =
        get w "report" (fun v ->
            if v = Wire.Null then Some None else Option.map Option.some (report v))
      in
      let* clock = get w "clock" clock in
      Ok (Debug_state { snapshot; trail; events; report; clock })
  | "mem_data" ->
      let* addr = get w "addr" Wire.int in
      let* view = get w "view" (one_of views) in
      let* bytes = get w "bytes" Wire.bytes in
      let* tags = get w "tags" Wire.bytes in
      let tag_ok c = c < '' in
      if Bytes.length bytes <> Bytes.length tags then Result.error "bad length"
      else if not (Seq.for_all tag_ok (Bytes.to_seq tags)) then Result.error "bad tag"
      else if addr < 0 || addr + Bytes.length tags > 0x10000 then Result.error "bad range"
      else Ok (Mem_data { addr; view; bytes; tags })
  | "error" ->
      let* text = get w "text" Wire.string in
      Ok (Error text)
  | k -> Result.error ("unknown message " ^ k)
