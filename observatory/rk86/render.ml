module Chrome = Hwfrp_sinks.Chrome_trace
module J = Hwfrp_sinks.Json

let format = "rk86-models/1"

(* the JSON lines: a codec for each kind of record, with its name in "ev" *)

(* a member whose value is always [v] *)
let always name v m = Jsont.Object.mem name (Jsont.enum ~kind:name [ (v, ()) ]) ~enc:(fun _ -> ()) m
let line c v = match Jsont_bytesrw.encode_string c v with Ok s -> s | Error e -> failwith e
let clock_c = Jsont.map ~kind:"clock" ~dec:Rk86_clock.of_int ~enc:Rk86_clock.to_int Jsont.int
let at = Rk86_clock.to_string

type header = { binding : string; profile : string }

let header_c =
  Jsont.Object.map ~kind:"header" (fun () binding profile -> { binding; profile })
  |> always "format" format
  |> Jsont.Object.mem "binding" Jsont.string ~enc:(fun h -> h.binding)
  |> Jsont.Object.mem "profile" Jsont.string ~enc:(fun h -> h.profile)
  |> Jsont.Object.finish

let header (b : Profile.binding) = line header_c { binding = b.name; profile = Profile.id }
let number = Jsont.option Jsont.int
let hex2 = function None -> "--" | Some v -> Printf.sprintf "%02x" v
let bytes_text l = String.concat " " (List.map hex2 l)

let bytes_c =
  Jsont.map ~kind:"bytes"
    ~dec:(fun s ->
      String.split_on_char ' ' s
      |> List.filter (( <> ) "")
      |> List.map (fun b -> int_of_string_opt ("0x" ^ b)))
    ~enc:bytes_text Jsont.string

(* a run of cells of a row that show alike: each mask has a bit for every line of the row *)
type effects = {
  row : int;
  column : int;
  count : int;
  attr : int;
  vsp : int;
  lten : int;
  rvv : int;
  hlgt : int;
}

let effects (f : Raster.frame) =
  let cell row column =
    let mask get =
      List.fold_left
        (fun m line ->
          match Raster.scan f ~row ~line ~column with
          | Some s when get s = Some true -> m lor (1 lsl line)
          | _ -> m)
        0 (List.init f.lines Fun.id)
    in
    let attr =
      Option.bind (Raster.scan f ~row ~line:0 ~column) (fun s -> s.attr) |> Option.value ~default:0
    in
    {
      row;
      column;
      count = 1;
      attr;
      vsp = mask (fun s -> s.vsp);
      lten = mask (fun s -> s.lten);
      rvv = mask (fun s -> s.rvv);
      hlgt = mask (fun s -> s.hlgt);
    }
  in
  List.concat_map
    (fun row ->
      List.fold_left
        (fun runs column ->
          let c = cell row column in
          match runs with
          | r :: rest when { c with column = r.column; count = r.count } = r ->
              { r with count = r.count + 1 } :: rest
          | _ -> c :: runs)
        [] (List.init f.columns Fun.id)
      |> List.rev)
    (List.init f.rows Fun.id)

let effects_c =
  Jsont.Object.map ~kind:"effects" (fun row column count attr vsp lten rvv hlgt ->
      { row; column; count; attr; vsp; lten; rvv; hlgt })
  |> Jsont.Object.mem "row" Jsont.int ~enc:(fun e -> e.row)
  |> Jsont.Object.mem "column" Jsont.int ~enc:(fun e -> e.column)
  |> Jsont.Object.mem "count" Jsont.int ~enc:(fun e -> e.count)
  |> Jsont.Object.mem "attr" Jsont.int ~enc:(fun e -> e.attr)
  |> Jsont.Object.mem "vsp" Jsont.int ~enc:(fun e -> e.vsp)
  |> Jsont.Object.mem "lten" Jsont.int ~enc:(fun e -> e.lten)
  |> Jsont.Object.mem "rvv" Jsont.int ~enc:(fun e -> e.rvv)
  |> Jsont.Object.mem "hlgt" Jsont.int ~enc:(fun e -> e.hlgt)
  |> Jsont.Object.finish

type field = {
  field : int option;
  first : Rk86_clock.t;
  cycle : Rk86_clock.t;
  columns : int;
  lines : int;
  complete : bool;
  cursor : (int * int) option;
  codes : int option list list;
  text : string list;
  effects : effects list;
}

let field_of (f : Raster.frame) =
  let rows = List.init f.rows (fun row -> Raster.codes f ~row) in
  {
    field = f.field;
    first = f.first;
    cycle = f.cycle;
    columns = f.columns;
    lines = f.lines;
    complete = f.complete;
    cursor = Raster.cursor f;
    codes = List.map Array.to_list rows;
    text = List.map Raster.line rows;
    effects = effects f;
  }

(* a cell, as [row, column] *)
let cell_c =
  Jsont.map ~kind:"cell"
    ~dec:(function [ r; c ] -> (r, c) | _ -> failwith "a cell is a row and a column")
    ~enc:(fun (r, c) -> [ r; c ])
    Jsont.(list int)

let field_c =
  Jsont.Object.map ~kind:"field"
    (fun () field first cycle columns lines complete cursor codes text effects ->
      { field; first; cycle; columns; lines; complete; cursor; codes; text; effects })
  |> always "ev" "field"
  |> Jsont.Object.mem "field" number ~enc:(fun (f : field) -> f.field)
  |> Jsont.Object.mem "first" clock_c ~enc:(fun f -> f.first)
  |> Jsont.Object.mem "cycle" clock_c ~enc:(fun f -> f.cycle)
  |> Jsont.Object.mem "columns" Jsont.int ~enc:(fun f -> f.columns)
  |> Jsont.Object.mem "lines" Jsont.int ~enc:(fun f -> f.lines)
  |> Jsont.Object.mem "complete" Jsont.bool ~enc:(fun f -> f.complete)
  |> Jsont.Object.mem "cursor" (Jsont.option cell_c) ~enc:(fun f -> f.cursor)
  |> Jsont.Object.mem "codes" (Jsont.list bytes_c) ~enc:(fun f -> f.codes)
  |> Jsont.Object.mem "text" Jsont.(list string) ~enc:(fun f -> f.text)
  |> Jsont.Object.mem "effects" (Jsont.list effects_c) ~enc:(fun f -> f.effects)
  |> Jsont.Object.finish

let dma_row_c =
  Jsont.Object.map ~kind:"dma row" (fun () field row first last bytes underrun ->
      { Dma_feed.field; row; first; last; bytes; underrun })
  |> always "ev" "dma_row"
  |> Jsont.Object.mem "field" number ~enc:(fun (r : Dma_feed.row) -> r.field)
  |> Jsont.Object.mem "row" number ~enc:(fun (r : Dma_feed.row) -> r.row)
  |> Jsont.Object.mem "first" clock_c ~enc:(fun (r : Dma_feed.row) -> r.first)
  |> Jsont.Object.mem "last" clock_c ~enc:(fun (r : Dma_feed.row) -> r.last)
  |> Jsont.Object.mem "bytes" bytes_c ~enc:(fun (r : Dma_feed.row) -> r.bytes)
  |> Jsont.Object.mem "underrun" Jsont.bool ~enc:(fun (r : Dma_feed.row) -> r.underrun)
  |> Jsont.Object.finish

let why_c =
  Jsont.enum ~kind:"why"
    (List.map
       (fun w -> (Dma_feed.why_name w, w))
       Dma_feed.[ Underrun; Screen_ended; Not_fed; Display_off ])

let code_c =
  Jsont.Object.map ~kind:"code" (fun row column byte -> (row, (column, byte)))
  |> Jsont.Object.mem "row" Jsont.int ~enc:fst
  |> Jsont.Object.mem "column" Jsont.int ~enc:(fun (_, (c, _)) -> c)
  |> Jsont.Object.mem "byte" Jsont.int ~enc:(fun (_, (_, b)) -> b)
  |> Jsont.Object.finish

let explained_c =
  Jsont.Object.map ~kind:"explained" (fun row why -> (row, why))
  |> Jsont.Object.mem "row" Jsont.int ~enc:fst
  |> Jsont.Object.mem "why" why_c ~enc:snd
  |> Jsont.Object.finish

let mismatched_c =
  Jsont.Object.map ~kind:"mismatched" (fun row columns -> (row, columns))
  |> Jsont.Object.mem "row" Jsont.int ~enc:fst
  |> Jsont.Object.mem "columns" Jsont.(list int) ~enc:snd
  |> Jsont.Object.finish

let flat l = List.concat_map (fun (row, codes) -> List.map (fun c -> (row, c)) codes) l

let grouped l =
  List.fold_right
    (fun (row, c) -> function
      | (r, codes) :: rest when r = row -> (r, c :: codes) :: rest | rest -> (row, [ c ]) :: rest)
    l []

let check_c =
  Jsont.Object.map ~kind:"field check"
    (fun () field cycle rows matched controls explained mismatched ->
      let controls = grouped controls in
      { Dma_feed.field; cycle; rows; matched; controls; explained; mismatched })
  |> always "ev" "field_check"
  |> Jsont.Object.mem "field" number ~enc:(fun (r : Dma_feed.report) -> r.field)
  |> Jsont.Object.mem "cycle" clock_c ~enc:(fun (r : Dma_feed.report) -> r.cycle)
  |> Jsont.Object.mem "rows" Jsont.int ~enc:(fun (r : Dma_feed.report) -> r.rows)
  |> Jsont.Object.mem "matched" Jsont.int ~enc:(fun (r : Dma_feed.report) -> r.matched)
  |> Jsont.Object.mem "controls" (Jsont.list code_c) ~enc:(fun (r : Dma_feed.report) ->
      flat r.controls)
  |> Jsont.Object.mem "explained" (Jsont.list explained_c) ~enc:(fun (r : Dma_feed.report) ->
      r.explained)
  |> Jsont.Object.mem "mismatched" (Jsont.list mismatched_c) ~enc:(fun (r : Dma_feed.report) ->
      r.mismatched)
  |> Jsont.Object.finish

let owner_c =
  Jsont.enum ~kind:"owner" (List.map (fun o -> (Commits.owner_name o, o)) Commits.[ Cpu; Dma ])

let vram_write_c =
  Jsont.Object.map ~kind:"video write" (fun () cycle epoch addr row column data owner ->
      { Vram.cycle; epoch; addr; row; column; data; owner })
  |> always "ev" "vram_write"
  |> Jsont.Object.mem "cycle" clock_c ~enc:(fun (w : Vram.write) -> w.cycle)
  |> Jsont.Object.mem "epoch" Jsont.int ~enc:(fun (w : Vram.write) -> w.epoch)
  |> Jsont.Object.mem "addr" Jsont.int ~enc:(fun (w : Vram.write) -> w.addr)
  |> Jsont.Object.mem "row" Jsont.int ~enc:(fun (w : Vram.write) -> w.row)
  |> Jsont.Object.mem "column" Jsont.int ~enc:(fun (w : Vram.write) -> w.column)
  |> Jsont.Object.mem "data" number ~enc:(fun (w : Vram.write) -> w.data)
  |> Jsont.Object.mem "owner" (Jsont.option owner_c) ~enc:(fun (w : Vram.write) -> w.owner)
  |> Jsont.Object.finish

(* the monitor model: a phase by its kind, with the letter or the address that goes with it *)

type phase = { cycle : Rk86_clock.t; kind : string; letter : string option; addr : int option }

let phase_of ~cycle (p : Monitor.phase) =
  let v ?letter ?addr kind = { cycle; kind; letter; addr } in
  match p with
  | Boot -> v "boot"
  | Prompt -> v "prompt"
  | Line_input -> v "line_input"
  | Parse -> v "parse"
  | Command c -> v ~letter:(String.make 1 c) "command"
  | User a -> v ~addr:a "user"
  | Breakpoint_return a -> v ?addr:a "breakpoint_return"

let phase_c =
  Jsont.Object.map ~kind:"phase" (fun () cycle kind letter addr -> { cycle; kind; letter; addr })
  |> always "ev" "phase"
  |> Jsont.Object.mem "cycle" clock_c ~enc:(fun (p : phase) -> p.cycle)
  |> Jsont.Object.mem "phase" Jsont.string ~enc:(fun p -> p.kind)
  |> Jsont.Object.opt_mem "command" Jsont.string ~enc:(fun p -> p.letter)
  |> Jsont.Object.opt_mem "addr" Jsont.int ~enc:(fun p -> p.addr)
  |> Jsont.Object.finish

type routine = {
  name : string;
  at : int;
  first : Rk86_clock.t;
  last : Rk86_clock.t;
  depth : int;
  returned : bool;
}

let routine_c =
  Jsont.Object.map ~kind:"routine" (fun () name at first last depth returned ->
      { name; at; first; last; depth; returned })
  |> always "ev" "routine"
  |> Jsont.Object.mem "name" Jsont.string ~enc:(fun (r : routine) -> r.name)
  |> Jsont.Object.mem "addr" Jsont.int ~enc:(fun r -> r.at)
  |> Jsont.Object.mem "first" clock_c ~enc:(fun r -> r.first)
  |> Jsont.Object.mem "last" clock_c ~enc:(fun r -> r.last)
  |> Jsont.Object.mem "depth" Jsont.int ~enc:(fun r -> r.depth)
  |> Jsont.Object.mem "returned" Jsont.bool ~enc:(fun r -> r.returned)
  |> Jsont.Object.finish

let line_c =
  Jsont.Object.map ~kind:"line" (fun () cycle text ended -> (cycle, text, ended))
  |> always "ev" "line"
  |> Jsont.Object.mem "cycle" clock_c ~enc:(fun (c, _, _) -> c)
  |> Jsont.Object.mem "text" Jsont.string ~enc:(fun (_, t, _) -> t)
  |> Jsont.Object.mem "ended"
       (Jsont.enum ~kind:"ended" [ ("enter", Monitor.Enter); ("dot", Monitor.Dot) ])
       ~enc:(fun (_, _, e) -> e)
  |> Jsont.Object.finish

type command = {
  cycle : Rk86_clock.t;
  letter : string;
  parameters : int option list option;
  second : bool option;
}

let command_c =
  Jsont.Object.map ~kind:"command" (fun () cycle letter parameters second ->
      { cycle; letter; parameters; second })
  |> always "ev" "command"
  |> Jsont.Object.mem "cycle" clock_c ~enc:(fun (c : command) -> c.cycle)
  |> Jsont.Object.mem "command" Jsont.string ~enc:(fun c -> c.letter)
  |> Jsont.Object.opt_mem "parameters" (Jsont.list number) ~enc:(fun c -> c.parameters)
  |> Jsont.Object.mem "second" (Jsont.option Jsont.bool) ~enc:(fun c -> c.second)
  |> Jsont.Object.finish

let refused_c =
  Jsont.Object.map ~kind:"refused" (fun () cycle -> cycle)
  |> always "ev" "refused"
  |> Jsont.Object.mem "cycle" clock_c ~enc:Fun.id
  |> Jsont.Object.finish

(* a breakpoint planted, or put back *)
type breakpoint = { cycle : Rk86_clock.t; addr : int; byte : int option; original : bool option }

let breakpoint_c name =
  Jsont.Object.map ~kind:name (fun () cycle addr byte original -> { cycle; addr; byte; original })
  |> always "ev" name
  |> Jsont.Object.mem "cycle" clock_c ~enc:(fun (b : breakpoint) -> b.cycle)
  |> Jsont.Object.mem "addr" Jsont.int ~enc:(fun b -> b.addr)
  |> Jsont.Object.mem "byte" number ~enc:(fun b -> b.byte)
  |> Jsont.Object.opt_mem "original" Jsont.bool ~enc:(fun b -> b.original)
  |> Jsont.Object.finish

type cursor = { cycle : Rk86_clock.t; addr : int option; x : int option; y : int option }

let cursor_c =
  Jsont.Object.map ~kind:"cursor" (fun () cycle addr x y -> { cycle; addr; x; y })
  |> always "ev" "cursor"
  |> Jsont.Object.mem "cycle" clock_c ~enc:(fun (c : cursor) -> c.cycle)
  |> Jsont.Object.mem "addr" number ~enc:(fun c -> c.addr)
  |> Jsont.Object.mem "x" number ~enc:(fun c -> c.x)
  |> Jsont.Object.mem "y" number ~enc:(fun c -> c.y)
  |> Jsont.Object.finish

let ruslat_c =
  Jsont.Object.map ~kind:"ruslat" (fun () cycle rus -> (cycle, rus))
  |> always "ev" "ruslat"
  |> Jsont.Object.mem "cycle" clock_c ~enc:fst
  |> Jsont.Object.mem "rus" (Jsont.option Jsont.bool) ~enc:snd
  |> Jsont.Object.finish

let monitor_json : Monitor.out -> string = function
  | Phase p -> line phase_c (phase_of ~cycle:p.cycle p.phase)
  | Routine r ->
      line routine_c
        {
          name = r.name;
          at = r.addr;
          first = r.first;
          last = r.last;
          depth = r.depth;
          returned = r.returned;
        }
  | Line l -> line line_c (l.cycle, l.text, l.ended)
  | Command_line c ->
      line command_c
        {
          cycle = c.cycle;
          letter = String.make 1 c.letter;
          parameters = Option.map (fun (a, b, c) -> [ a; b; c ]) c.parameters;
          second = c.second;
        }
  | Refused r -> line refused_c r.cycle
  | Planted p ->
      line (breakpoint_c "planted")
        { cycle = p.cycle; addr = p.addr; byte = p.saved; original = None }
  | Restored r ->
      line (breakpoint_c "restored")
        { cycle = r.cycle; addr = r.addr; byte = r.value; original = Some r.original }
  | Cursor c -> line cursor_c { cycle = c.cycle; addr = c.addr; x = c.x; y = c.y }
  | Ruslat r -> line ruslat_c (r.cycle, r.rus)

(* the keyboard model *)

type key = { cycle : Rk86_clock.t; key : string; since : Rk86_clock.t option; reads : int option }

let key_c name =
  Jsont.Object.map ~kind:name (fun () cycle key since reads -> { cycle; key; since; reads })
  |> always "ev" name
  |> Jsont.Object.mem "cycle" clock_c ~enc:(fun (k : key) -> k.cycle)
  |> Jsont.Object.mem "key" Jsont.string ~enc:(fun k -> k.key)
  |> Jsont.Object.opt_mem "since" clock_c ~enc:(fun k -> k.since)
  |> Jsont.Object.opt_mem "reads" Jsont.int ~enc:(fun k -> k.reads)
  |> Jsont.Object.finish

type scans = {
  first : Rk86_clock.t;
  last : Rk86_clock.t;
  reads : int;
  single : int;
  held : string list;
}

let scans_c =
  Jsont.Object.map ~kind:"scans" (fun () first last reads single held ->
      { first; last; reads; single; held })
  |> always "ev" "scans"
  |> Jsont.Object.mem "first" clock_c ~enc:(fun (s : scans) -> s.first)
  |> Jsont.Object.mem "last" clock_c ~enc:(fun s -> s.last)
  |> Jsont.Object.mem "reads" Jsont.int ~enc:(fun s -> s.reads)
  |> Jsont.Object.mem "single" Jsont.int ~enc:(fun s -> s.single)
  |> Jsont.Object.mem "held" (Jsont.list Jsont.string) ~enc:(fun s -> s.held)
  |> Jsont.Object.finish

let keyboard_json : Keyboard_model.out -> string = function
  | Down d -> line (key_c "key_down") { cycle = d.cycle; key = d.key; since = None; reads = None }
  | Up u ->
      line (key_c "key_up")
        { cycle = u.cycle; key = u.key; since = Some u.since; reads = Some u.reads }
  | Scans s ->
      line scans_c
        { first = s.first; last = s.last; reads = s.reads; single = s.single; held = s.held }

(* the bus owner model *)

type owner = {
  field : int option;
  row : int option;
  first : Rk86_clock.t;
  last : Rk86_clock.t;
  rows : int option;
  owned : int;
  bursts : int;
  bytes : int;
  cpu : int;
}

let owner_c name =
  Jsont.Object.map ~kind:name (fun () field row first last rows owned bursts bytes cpu ->
      { field; row; first; last; rows; owned; bursts; bytes; cpu })
  |> always "ev" name
  |> Jsont.Object.mem "field" number ~enc:(fun (o : owner) -> o.field)
  |> Jsont.Object.opt_mem "row" Jsont.int ~enc:(fun o -> o.row)
  |> Jsont.Object.mem "first" clock_c ~enc:(fun o -> o.first)
  |> Jsont.Object.mem "last" clock_c ~enc:(fun o -> o.last)
  |> Jsont.Object.opt_mem "rows" Jsont.int ~enc:(fun o -> o.rows)
  |> Jsont.Object.mem "owned" Jsont.int ~enc:(fun o -> o.owned)
  |> Jsont.Object.mem "bursts" Jsont.int ~enc:(fun o -> o.bursts)
  |> Jsont.Object.mem "bytes" Jsont.int ~enc:(fun o -> o.bytes)
  |> Jsont.Object.mem "cpu" Jsont.int ~enc:(fun o -> o.cpu)
  |> Jsont.Object.finish

let violation_c =
  Jsont.Object.map ~kind:"bus_violation" (fun () cycle what -> (cycle, what))
  |> always "ev" "bus_violation"
  |> Jsont.Object.mem "cycle" clock_c ~enc:fst
  |> Jsont.Object.mem "what" Jsont.string ~enc:snd
  |> Jsont.Object.finish

let bus_json : Bus_owner.out -> string = function
  | Row r ->
      line (owner_c "bus_row")
        {
          field = r.field;
          row = Some (Option.value r.row ~default:(-1));
          first = r.first;
          last = r.last;
          rows = None;
          owned = r.owned;
          bursts = r.bursts;
          bytes = r.bytes;
          cpu = r.cpu;
        }
  | Field f ->
      line (owner_c "bus_field")
        {
          field = f.field;
          row = None;
          first = f.first;
          last = f.last;
          rows = Some f.rows;
          owned = f.owned;
          bursts = f.bursts;
          bytes = f.bytes;
          cpu = f.cpu;
        }
  | Violation v -> line violation_c (v.cycle, v.what)

let to_json : Analysis.record -> string = function
  | Keyboard o -> keyboard_json o
  | Bus_owner o -> bus_json o
  | Monitor o -> monitor_json o
  | Field f -> line field_c (field_of f)
  | Dma_row r -> line dma_row_c r
  | Field_check r -> line check_c r
  | Vram_write w -> line vram_write_c w

(* text *)

let dec = function None -> "~" | Some v -> string_of_int v
let row_name (r : Dma_feed.row) = Printf.sprintf "f=%s r=%s" (dec r.field) (dec r.row)

let check_text (r : Dma_feed.report) =
  let each name f = function
    | [] -> []
    | l -> [ Printf.sprintf "  %s: %s" name (String.concat ", " (List.map f l)) ]
  in
  Printf.sprintf "@%s field %s check: %d rows, %d as fed, %d explained, %d mismatched" (at r.cycle)
    (dec r.field) r.rows r.matched (List.length r.explained) (List.length r.mismatched)
  :: each "codes"
       (fun (row, codes) ->
         Printf.sprintf "row %d %s" row
           (String.concat " " (List.map (fun (c, b) -> Printf.sprintf "%d=%02x" c b) codes)))
       r.controls
  @ each "explained"
      (fun (row, why) -> Printf.sprintf "row %d %s" row (Dma_feed.why_name why))
      r.explained
  @ each "mismatched"
      (fun (row, columns) ->
        Printf.sprintf "row %d columns %s" row (String.concat " " (List.map string_of_int columns)))
      r.mismatched

let hex4 = function None -> "~" | Some v -> Printf.sprintf "%04x" v

let monitor_text : Monitor.out -> string = function
  | Phase p -> Printf.sprintf "@%s monitor: %s" (at p.cycle) (Monitor.phase_name p.phase)
  | Routine r ->
      Printf.sprintf "@%s-%s routine %s%s%s" (at r.first) (at r.last) (String.make r.depth ' ')
        r.name
        (if r.returned then "" else ", cut off")
  | Line l ->
      Printf.sprintf "@%s line %S ended by %s" (at l.cycle) l.text
        (match l.ended with Enter -> "enter" | Dot -> "a dot")
  | Command_line c ->
      Printf.sprintf "@%s command %c%s%s" (at c.cycle) c.letter
        (match c.parameters with
        | None -> ""
        | Some (a, b, c) -> Printf.sprintf " %s %s %s" (hex4 a) (hex4 b) (hex4 c))
        (if c.second = Some true then ", second typed" else "")
  | Refused r -> Printf.sprintf "@%s the monitor refuses" (at r.cycle)
  | Planted p -> Printf.sprintf "@%s breakpoint at %04x over %s" (at p.cycle) p.addr (hex2 p.saved)
  | Restored r ->
      Printf.sprintf "@%s breakpoint at %04x gets %s%s" (at r.cycle) r.addr (hex2 r.value)
        (if r.original then ", its byte" else ", not its byte")
  | Cursor c ->
      Printf.sprintf "@%s cursor %s x=%s y=%s" (at c.cycle) (hex4 c.addr) (dec c.x) (dec c.y)
  | Ruslat r ->
      Printf.sprintf "@%s ruslat %s" (at r.cycle)
        (match r.rus with None -> "~" | Some true -> "rus" | Some false -> "lat")

let keyboard_text : Keyboard_model.out -> string = function
  | Down d -> Printf.sprintf "@%s key %s down" (at d.cycle) d.key
  | Up u ->
      Printf.sprintf "@%s key %s up, down since @%s, found by %d reads" (at u.cycle) u.key
        (at u.since) u.reads
  | Scans s ->
      Printf.sprintf "@%s-%s port B read %d times, %d with one line selected%s" (at s.first)
        (at s.last) s.reads s.single
        (if s.held = [] then "" else ", still down: " ^ String.concat " " s.held)

let bus_text : Bus_owner.out -> string = function
  | Row r ->
      Printf.sprintf "@%s-%s bus row %s of field %s: held %d clocks in %d bursts, %d DMA, %d CPU"
        (at r.first) (at r.last) (dec r.row) (dec r.field) r.owned r.bursts r.bytes r.cpu
  | Field f ->
      Printf.sprintf "@%s-%s bus field %s: %d rows, held %d clocks in %d bursts, %d DMA, %d CPU"
        (at f.first) (at f.last) (dec f.field) f.rows f.owned f.bursts f.bytes f.cpu
  | Violation v -> Printf.sprintf "@%s bus: %s" (at v.cycle) v.what

let to_text : Analysis.record -> string list = function
  | Keyboard o -> [ keyboard_text o ]
  | Bus_owner o -> [ bus_text o ]
  | Monitor o -> [ monitor_text o ]
  | Field f -> Raster.text f
  | Dma_row r ->
      [
        Printf.sprintf "@%s-%s dma %s: %d bytes%s" (at r.first) (at r.last) (row_name r)
          (List.length r.bytes)
          (if r.underrun then ", underrun" else "");
      ]
  | Field_check r -> check_text r
  | Vram_write w ->
      [
        Printf.sprintf "@%s video %d,%d = %s %s" (at w.cycle) w.row w.column (hex2 w.data)
          (Option.fold w.owner ~none:"~" ~some:Commits.owner_name);
      ]

(* Perfetto, with hwfrp's writer *)

let stamp : Monitor.out -> Rk86_clock.t = function
  | Phase p -> p.cycle
  | Routine r -> r.first
  | Line l -> l.cycle
  | Command_line c -> c.cycle
  | Refused r -> r.cycle
  | Planted p -> p.cycle
  | Restored r -> r.cycle
  | Cursor c -> c.cycle
  | Ruslat r -> r.cycle

let lanes =
  [ "monitor"; "routines"; "keyboard"; "bus owner"; "fields"; "dma rows"; "video RAM"; "checks" ]

let instant lane name at = Chrome.Instant { lane; name; at = Rk86_clock.to_int at; args = [] }

(* a record on its own; the phases of the monitor span from one to the next, which {!timeline} adds *)
let events : Analysis.record -> Chrome.event list = function
  | Keyboard (Down _) -> []
  | Keyboard (Up u) ->
      [
        Chrome.Span
          {
            lane = "keyboard";
            name = u.key;
            start = Rk86_clock.to_int u.since;
            stop = Rk86_clock.to_int u.cycle;
            args = [];
          };
      ]
  | Keyboard (Scans _) -> []
  | Bus_owner (Row r) ->
      [
        Chrome.Span
          {
            lane = "bus owner";
            name = Printf.sprintf "row %s held %d" (dec r.row) r.owned;
            start = Rk86_clock.to_int r.first;
            stop = Rk86_clock.to_int r.last;
            args = [ ("bursts", J.Int r.bursts); ("bytes", J.Int r.bytes); ("cpu", J.Int r.cpu) ];
          };
      ]
  | Bus_owner (Field _) -> []
  | Bus_owner (Violation v) -> [ instant "checks" (bus_text (Violation v)) v.cycle ]
  | Monitor (Routine r) ->
      [
        Chrome.Span
          {
            lane = "routines";
            name = r.name;
            start = Rk86_clock.to_int r.first;
            stop = Rk86_clock.to_int r.last;
            args = [];
          };
      ]
  | Monitor (Phase _) -> []
  | Monitor (Cursor _ as o) | Monitor (Ruslat _ as o) ->
      [ instant "video RAM" (monitor_text o) (stamp o) ]
  | Monitor o -> [ instant "monitor" (monitor_text o) (stamp o) ]
  | Field f ->
      [
        Chrome.Span
          {
            lane = "fields";
            name = "field " ^ dec f.field;
            start = Rk86_clock.to_int f.first;
            stop = Rk86_clock.to_int f.cycle;
            args = [ ("complete", J.Bool f.complete) ];
          };
      ]
  | Dma_row r ->
      [
        Chrome.Span
          {
            lane = "dma rows";
            name = row_name r;
            start = Rk86_clock.to_int r.first;
            stop = Rk86_clock.to_int r.last;
            args = [ ("bytes", J.Int (List.length r.bytes)); ("underrun", J.Bool r.underrun) ];
          };
      ]
  | Field_check r ->
      if r.mismatched = [] then []
      else
        [
          Chrome.Instant
            {
              lane = "checks";
              name = "field " ^ dec r.field ^ " differs from its feed";
              at = Rk86_clock.to_int r.cycle;
              args = [ ("rows", J.Int (List.length r.mismatched)) ];
            };
        ]
  | Vram_write w ->
      [
        Chrome.Instant
          {
            lane = "video RAM";
            name = Printf.sprintf "%d,%d = %s" w.row w.column (hex2 w.data);
            at = Rk86_clock.to_int w.cycle;
            args = [];
          };
      ]

(* the Perfetto events of the records as they are pulled; a phase of the monitor lasts to the next,
   the one open at the end to the last cycle any record names *)
let timeline records =
  let span ~stop (name, start) =
    Chrome.Span { lane = "monitor"; name; start; stop = max start stop; args = [] }
  in
  let step (open_, last, _) = function
    | Some (Analysis.Monitor (Phase p)) ->
        let cycle = Rk86_clock.to_int p.cycle in
        let ended = Option.to_list (Option.map (span ~stop:(cycle - 1)) open_) in
        (Some (Monitor.phase_name p.phase, cycle), max last cycle, ended)
    | Some r ->
        let l = events r in
        let reach = function Chrome.Span s -> s.stop | Instant i -> i.at | Counter c -> c.at in
        (open_, List.fold_left (fun m e -> max m (reach e)) last l, l)
    | None -> (None, last, Option.to_list (Option.map (span ~stop:last) open_))
  in
  Seq.append (Seq.map Option.some records) (Seq.return None)
  |> Seq.scan step (None, 0, [])
  |> Seq.concat_map (fun (_, _, l) -> List.to_seq l)

(* files *)

let ( // ) = Filename.concat

let rec make_dir d =
  if not (Sys.file_exists d) then (
    make_dir (Filename.dirname d);
    Sys.mkdir d 0o755)

let open_trace file =
  try Ok (Hwfrp_native.open_file file)
  with e -> Error (Printf.sprintf "%s: %s" file (Printexc.to_string e))

let observed ?ram b tr use =
  Observe.with_events b tr (fun events -> use (Analysis.records ?ram events))
  |> Result.map_error (String.concat "\n")

let models ?ram (b : Profile.binding) ~trace ~dir =
  try
    Result.bind (open_trace trace) (fun tr ->
        Result.bind
          (Result.map_error (String.concat "\n") (Observe.bind_check b tr))
          (fun () ->
            make_dir dir;
            let file name f = Out_channel.with_open_bin (dir // name) f in
            file "models.jsonl" (fun jsonl ->
                file "models.txt" (fun text ->
                    file "perfetto.json" (fun chrome ->
                        let put oc s =
                          output_string oc s;
                          output_char oc '\n'
                        in
                        put jsonl (header b);
                        observed ?ram b tr (fun records ->
                            let events =
                              timeline
                                (Seq.map
                                   (fun r ->
                                     put jsonl (to_json r);
                                     List.iter (put text) (to_text r);
                                     r)
                                   records)
                            in
                            Chrome.output chrome
                              [ { Chrome.name = "rk86 " ^ b.name; lanes; events } ])
                        |> Result.map snd)))))
  with Sys_error e -> Error e

type at = Cycle of int | Frame of int

(* the video RAM as the writes up to master cycle [n] leave it; they come in time order *)
let memory_at ?ram b tr n =
  Observe.fold b tr ~init:(Vram.init ?ram ()) ~f:(fun v e ->
      if Rk86_clock.to_int (Events.cycle e) <= n then fst (Vram.step v e) else v)
  |> Result.map (fun (v, _) -> Vram.text v)

(* the first completed field that [wanted] takes, with the models as its end left them *)
let field_where ?ram b tr wanted =
  let step (state, found) e =
    if found <> None then (state, found)
    else
      let state, records = Analysis.step state e in
      let pick = function Analysis.Field f when wanted f -> Some (f, state) | _ -> None in
      (state, List.find_map pick records)
  in
  Observe.fold b tr ~init:(Analysis.init ?ram (), None) ~f:step
  |> Result.map (fun ((_, found), _) -> found)

let screen ?ram ?(vram = false) b tr at =
  let errors r = Result.map_error (String.concat "\n") r in
  let wanted (f : Raster.frame) =
    match at with Cycle n -> Rk86_clock.to_int f.cycle >= n | Frame k -> f.field = Some k
  in
  match at with
  | Cycle n when vram -> errors (memory_at ?ram b tr n)
  | _ ->
      Result.bind
        (errors (field_where ?ram b tr wanted))
        (function
          | Some (f, state) -> Ok (if vram then Vram.text (Analysis.vram state) else Raster.text f)
          | None -> (
              match at with
              | Cycle n -> Error (Printf.sprintf "no field ends at or after master cycle %d" n)
              | Frame k -> Error (Printf.sprintf "no field %d was scanned to its end" k)))
