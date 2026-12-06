module Chrome = Hwfrp_sinks.Chrome_trace
module J = Hwfrp_sinks.Json

let format = "rk86-models/1"

(* the JSON lines: a codec for each kind of record, with its name in "ev" *)

(* a member whose value is always [v] *)
let always name v m = Jsont.Object.mem name (Jsont.enum ~kind:name [ (v, ()) ]) ~enc:(fun _ -> ()) m
let line c v = match Jsont_bytesrw.encode_string c v with Ok s -> s | Error e -> failwith e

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
  first : int;
  cycle : int;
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
  |> Jsont.Object.mem "first" Jsont.int ~enc:(fun f -> f.first)
  |> Jsont.Object.mem "cycle" Jsont.int ~enc:(fun f -> f.cycle)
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
  |> Jsont.Object.mem "first" Jsont.int ~enc:(fun (r : Dma_feed.row) -> r.first)
  |> Jsont.Object.mem "last" Jsont.int ~enc:(fun (r : Dma_feed.row) -> r.last)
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
  |> Jsont.Object.mem "cycle" Jsont.int ~enc:(fun (r : Dma_feed.report) -> r.cycle)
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
  |> Jsont.Object.mem "cycle" Jsont.int ~enc:(fun (w : Vram.write) -> w.cycle)
  |> Jsont.Object.mem "epoch" Jsont.int ~enc:(fun (w : Vram.write) -> w.epoch)
  |> Jsont.Object.mem "addr" Jsont.int ~enc:(fun (w : Vram.write) -> w.addr)
  |> Jsont.Object.mem "row" Jsont.int ~enc:(fun (w : Vram.write) -> w.row)
  |> Jsont.Object.mem "column" Jsont.int ~enc:(fun (w : Vram.write) -> w.column)
  |> Jsont.Object.mem "data" number ~enc:(fun (w : Vram.write) -> w.data)
  |> Jsont.Object.mem "owner" (Jsont.option owner_c) ~enc:(fun (w : Vram.write) -> w.owner)
  |> Jsont.Object.finish

let to_json : Analysis.record -> string = function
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
  Printf.sprintf "@%d field %s check: %d rows, %d as fed, %d explained, %d mismatched" r.cycle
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

let to_text : Analysis.record -> string list = function
  | Field f -> Raster.text f
  | Dma_row r ->
      [
        Printf.sprintf "@%d-%d dma %s: %d bytes%s" r.first r.last (row_name r) (List.length r.bytes)
          (if r.underrun then ", underrun" else "");
      ]
  | Field_check r -> check_text r
  | Vram_write w ->
      [
        Printf.sprintf "@%d video %d,%d = %s %s" w.cycle w.row w.column (hex2 w.data)
          (Option.fold w.owner ~none:"~" ~some:Commits.owner_name);
      ]

(* Perfetto, with hwfrp's writer *)

let lanes = [ "fields"; "dma rows"; "video RAM"; "checks" ]

let perfetto : Analysis.record -> Chrome.event list = function
  | Field f ->
      [
        Chrome.Span
          {
            lane = "fields";
            name = "field " ^ dec f.field;
            start = f.first;
            stop = f.cycle;
            args = [ ("complete", J.Bool f.complete) ];
          };
      ]
  | Dma_row r ->
      [
        Chrome.Span
          {
            lane = "dma rows";
            name = row_name r;
            start = r.first;
            stop = r.last;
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
              at = r.cycle;
              args = [ ("rows", J.Int (List.length r.mismatched)) ];
            };
        ]
  | Vram_write w ->
      [
        Chrome.Instant
          {
            lane = "video RAM";
            name = Printf.sprintf "%d,%d = %s" w.row w.column (hex2 w.data);
            at = w.cycle;
            args = [];
          };
      ]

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
                              Seq.concat_map
                                (fun r ->
                                  put jsonl (to_json r);
                                  List.iter (put text) (to_text r);
                                  List.to_seq (perfetto r))
                                records
                            in
                            Chrome.output chrome
                              [ { Chrome.name = "rk86 " ^ b.name; lanes; events } ])
                        |> Result.map snd)))))
  with Sys_error e -> Error e

type at = Cycle of int | Frame of int

(* the video RAM as the writes up to master cycle [n] leave it; they come in time order *)
let memory_at ?ram b tr n =
  Observe.fold b tr ~init:(Vram.init ?ram ()) ~f:(fun v e ->
      if Events.cycle e <= n then fst (Vram.step v e) else v)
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
    match at with Cycle n -> f.cycle >= n | Frame k -> f.field = Some k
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
