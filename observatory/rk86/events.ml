type ppi = {
  cycle : int;
  write : bool;
  port : int option;
  data : int option;
  pa : int option;
  pb : int option;
  pc : int option;
}

type dma = {
  cycle : int;
  drq : bool option;
  hrq : bool option;
  hlda : bool option;
  dack : int option;
  tc : bool option;
}

type scan = {
  cycle : int;
  field : int option;
  row : int option;
  line : int option;
  column : int option;
  char : int option;
  attr : int option;
  vsp : bool option;
  lten : bool option;
  rvv : bool option;
  hlgt : bool option;
  cursor : bool option;
}

type fill = { cycle : int; buf : int option; field : int option; row : int option }

type crtc =
  | Scan of scan
  | Fill of fill
  | Frame of { cycle : int; field : int option }
  | Underrun of fill

type t =
  | Cpu of { first : int option; cycle : int; ev : I8080_trace.Events.t }
  | Bus of Commits.out
  | Ppi of ppi
  | Dma of dma
  | Crtc of crtc
  | Fetch of { cycle : int; addr : int }
  | Reset_release of { cycle : int }
  | Action of { cycle : int; marker : Samples.marker }

let crtc_cycle = function Scan s -> s.cycle | Fill f | Underrun f -> f.cycle | Frame f -> f.cycle

let cycle = function
  | Cpu c -> c.cycle
  | Bus o -> Commits.cycle o
  | Ppi p -> p.cycle
  | Dma d -> d.cycle
  | Crtc c -> crtc_cycle c
  | Fetch f -> f.cycle
  | Reset_release r -> r.cycle
  | Action a -> a.cycle

let port_name = function 0 -> "a" | 1 -> "b" | 2 -> "c" | _ -> "control"

(* JSON, as the i8080 events: hwfrp's writer *)

module J = Hwfrp_sinks.Json

let header (b : Profile.binding) =
  J.to_string
    (J.Obj
       [
         ("format", J.Str "rk86-events/1"); ("binding", J.Str b.name); ("profile", J.Str Profile.id);
       ])

let hex w = function None -> J.Null | Some v -> J.Str (Printf.sprintf "0x%0*x" w v)
let flag = function None -> J.Null | Some b -> J.Bool b

let bus_value o =
  let ev name rest = J.Obj (("ev", J.Str name) :: ("cycle", J.Int (Commits.cycle o)) :: rest) in
  match o with
  | Commits.Commit c ->
      ev "commit"
        [
          ("epoch", J.Int c.epoch);
          ("write", flag c.write);
          ("addr", hex 4 c.addr);
          ("data", hex 2 c.data);
          ("owner", Option.fold c.owner ~none:J.Null ~some:(fun o -> J.Str (Commits.owner_name o)));
        ]
  | Reset r -> ev "bus_reset" [ ("epoch", J.Int r.epoch) ]
  | Discarded d ->
      ev "discarded"
        [
          ("epoch", J.Int d.epoch);
          ("since", J.Int d.since);
          ("write", J.Bool d.write);
          ("addr", hex 4 d.addr);
          ("why", J.Str d.why);
        ]
  | Note n -> ev "bus_note" [ ("msg", J.Str n.msg) ]

let ppi_value (p : ppi) =
  J.Obj
    [
      ("ev", J.Str "ppi");
      ("cycle", J.Int p.cycle);
      ("write", J.Bool p.write);
      ("port", Option.fold p.port ~none:J.Null ~some:(fun a -> J.Str (port_name a)));
      ("data", hex 2 p.data);
      ("pa", hex 2 p.pa);
      ("pb", hex 2 p.pb);
      ("pc", hex 2 p.pc);
    ]

let dma_value (d : dma) =
  J.Obj
    [
      ("ev", J.Str "dma");
      ("cycle", J.Int d.cycle);
      ("drq", flag d.drq);
      ("hrq", flag d.hrq);
      ("hlda", flag d.hlda);
      ("dack", hex 1 d.dack);
      ("tc", flag d.tc);
    ]

let number = function None -> J.Null | Some n -> J.Int n

let crtc_value c =
  let ev name rest = J.Obj (("ev", J.Str name) :: ("cycle", J.Int (crtc_cycle c)) :: rest) in
  let row (f : fill) =
    [ ("buf", number f.buf); ("field", number f.field); ("row", number f.row) ]
  in
  match c with
  | Scan s ->
      ev "scan"
        [
          ("field", number s.field);
          ("row", number s.row);
          ("line", number s.line);
          ("column", number s.column);
          ("char", hex 2 s.char);
          ("attr", hex 2 s.attr);
          ("vsp", flag s.vsp);
          ("lten", flag s.lten);
          ("rvv", flag s.rvv);
          ("hlgt", flag s.hlgt);
          ("cursor", flag s.cursor);
        ]
  | Fill f -> ev "fill" (row f)
  | Frame f -> ev "frame" [ ("field", number f.field) ]
  | Underrun f -> ev "underrun" (row f)

let to_json = function
  | Bus o -> Some (J.to_string (bus_value o))
  | Ppi p -> Some (J.to_string (ppi_value p))
  | Dma d -> Some (J.to_string (dma_value d))
  | Crtc c -> Some (J.to_string (crtc_value c))
  | Fetch f ->
      Some
        (J.to_string
           (J.Obj [ ("ev", J.Str "fetch"); ("cycle", J.Int f.cycle); ("addr", hex 4 (Some f.addr)) ]))
  | Reset_release r ->
      Some (J.to_string (J.Obj [ ("ev", J.Str "reset_release"); ("cycle", J.Int r.cycle) ]))
  | Action _ -> None
  | Cpu { first; cycle; ev } ->
      let at =
        ("cycle", J.Int cycle)
        :: Option.to_list (Option.map (fun c -> ("first_cycle", J.Int c)) first)
      in
      Option.map
        (function
          | J.Obj (kind :: rest) -> J.to_string (J.Obj ((kind :: at) @ rest)) | v -> J.to_string v)
        (I8080_trace.Events.to_value ev)

(* text *)

let hexs w = function None -> "~" | Some v -> Printf.sprintf "%0*x" w v
let direction = function None -> "?" | Some true -> "w" | Some false -> "r"

let bus_text = function
  | Commits.Commit c ->
      Printf.sprintf "commit %s a=%s d=%s %s epoch=%d" (direction c.write) (hexs 4 c.addr)
        (hexs 2 c.data)
        (Option.fold c.owner ~none:"~" ~some:Commits.owner_name)
        c.epoch
  | Reset r -> Printf.sprintf "bus-reset epoch=%d" r.epoch
  | Discarded d ->
      Printf.sprintf "discarded %s a=%s since @%d epoch=%d: %s" (direction (Some d.write))
        (hexs 4 d.addr) d.since d.epoch d.why
  | Note n -> "bus-note " ^ n.msg

let ppi_text (p : ppi) =
  Printf.sprintf "ppi %s %s d=%s pa=%s pb=%s pc=%s" (direction (Some p.write))
    (Option.fold p.port ~none:"~" ~some:port_name)
    (hexs 2 p.data) (hexs 2 p.pa) (hexs 2 p.pb) (hexs 2 p.pc)

let level = function None -> "~" | Some b -> if b then "1" else "0"

let dma_text (d : dma) =
  Printf.sprintf "dma drq=%s hrq=%s hlda=%s dack=%s tc=%s" (level d.drq) (level d.hrq)
    (level d.hlda) (hexs 1 d.dack) (level d.tc)

let dec = function None -> "~" | Some v -> string_of_int v
let fill_text (f : fill) = Printf.sprintf "buf=%s f=%s r=%s" (dec f.buf) (dec f.field) (dec f.row)

let crtc_text = function
  | Scan s ->
      let set name = function
        | Some false -> ""
        | Some true -> " " ^ name
        | None -> " " ^ name ^ "=~"
      in
      Printf.sprintf "scan f=%s r=%s l=%s c=%s ch=%s attr=%s%s%s%s%s%s" (dec s.field) (dec s.row)
        (dec s.line) (dec s.column) (hexs 2 s.char) (hexs 2 s.attr) (set "vsp" s.vsp)
        (set "lten" s.lten) (set "rvv" s.rvv) (set "hlgt" s.hlgt) (set "cursor" s.cursor)
  | Fill f -> "fill " ^ fill_text f
  | Frame f -> Printf.sprintf "frame f=%s ends" (dec f.field)
  | Underrun f -> "underrun " ^ fill_text f

let action_text : Samples.marker -> string = function
  | Keys k -> Printf.sprintf "keys applied=%d keys=%016Lx modifiers=%x" k.applied k.keys k.modifiers
  | Reset -> "reset"
  | Load_start l -> "load-start " ^ l.sha256
  | Load_done l -> "load-done " ^ l.sha256

let to_text = function
  | Bus o -> Some (Printf.sprintf "@%d %s" (Commits.cycle o) (bus_text o))
  | Ppi p -> Some (Printf.sprintf "@%d %s" p.cycle (ppi_text p))
  | Dma d -> Some (Printf.sprintf "@%d %s" d.cycle (dma_text d))
  | Crtc c -> Some (Printf.sprintf "@%d %s" (crtc_cycle c) (crtc_text c))
  | Fetch f -> Some (Printf.sprintf "@%d fetch %04x" f.cycle f.addr)
  | Reset_release r -> Some (Printf.sprintf "@%d reset-release" r.cycle)
  | Action a -> Some (Printf.sprintf "@%d action %s" a.cycle (action_text a.marker))
  | Cpu { first; cycle; ev } ->
      Option.map
        (fun s ->
          match first with
          | Some f -> Printf.sprintf "@%d-%d %s" f cycle s
          | None -> Printf.sprintf "@%d %s" cycle s)
        (I8080_trace.Events.to_text ev)
