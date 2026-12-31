module Clock = Rk86_clock

type ppi = {
  cycle : Clock.t;
  write : bool;
  port : int option;
  data : int option;
  pa : int option;
  pb : int option;
  pc : int option;
}

type dma = {
  cycle : Clock.t;
  drq : bool option;
  hrq : bool option;
  hlda : bool option;
  dack : int option;
  tc : bool option;
}

type scan = {
  cycle : Clock.t;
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

type fill = { cycle : Clock.t; buf : int option; field : int option; row : int option }

type crtc =
  | Scan of scan
  | Fill of fill
  | Frame of { cycle : Clock.t; field : int option }
  | Underrun of fill

type t =
  | Cpu of { first : Clock.t option; cycle : Clock.t; ev : I8080_core.Events.t }
  | Bus of Commits.out
  | Ppi of ppi
  | Dma of dma
  | Crtc of crtc
  | Fetch of { cycle : Clock.t; addr : int }
  | Reset_release of { cycle : Clock.t }
  | Unsupported of { cycle : Clock.t; devices : int }
  | Action of { cycle : Clock.t; marker : Samples.marker }

let crtc_cycle = function Scan s -> s.cycle | Fill f | Underrun f -> f.cycle | Frame f -> f.cycle

let cycle = function
  | Cpu c -> c.cycle
  | Bus o -> Commits.cycle o
  | Ppi p -> p.cycle
  | Dma d -> d.cycle
  | Crtc c -> crtc_cycle c
  | Fetch f -> f.cycle
  | Reset_release r -> r.cycle
  | Unsupported u -> u.cycle
  | Action a -> a.cycle

let device_names devices =
  List.filteri (fun k _ -> devices land (1 lsl k) <> 0) [ "bus"; "crtc"; "ppi"; "dma" ]

let port_name = function 0 -> "a" | 1 -> "b" | 2 -> "c" | _ -> "control"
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
      Printf.sprintf "discarded %s a=%s since @%s epoch=%d: %s" (direction (Some d.write))
        (hexs 4 d.addr) (Clock.to_string d.since) d.epoch d.why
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
  | Keys k ->
      Printf.sprintf "keys applied=%s keys=%016Lx modifiers=%x" (Clock.to_string k.applied) k.keys
        k.modifiers
  | Reset -> "reset"
  | Load_start l -> "load-start " ^ l.sha256
  | Load_done l -> "load-done " ^ l.sha256

let at cycle = "@" ^ Clock.to_string cycle

let to_text = function
  | Bus o -> Some (Printf.sprintf "%s %s" (at (Commits.cycle o)) (bus_text o))
  | Ppi p -> Some (Printf.sprintf "%s %s" (at p.cycle) (ppi_text p))
  | Dma d -> Some (Printf.sprintf "%s %s" (at d.cycle) (dma_text d))
  | Crtc c -> Some (Printf.sprintf "%s %s" (at (crtc_cycle c)) (crtc_text c))
  | Fetch f -> Some (Printf.sprintf "%s fetch %04x" (at f.cycle) f.addr)
  | Reset_release r -> Some (at r.cycle ^ " reset-release")
  | Unsupported u ->
      Some
        (Printf.sprintf "%s unsupported %s" (at u.cycle)
           (String.concat "," (device_names u.devices)))
  | Action a -> Some (Printf.sprintf "%s action %s" (at a.cycle) (action_text a.marker))
  | Cpu { first; cycle; ev } ->
      Option.map
        (fun s ->
          match first with
          | Some f -> Printf.sprintf "%s-%s %s" (at f) (Clock.to_string cycle) s
          | None -> Printf.sprintf "%s %s" (at cycle) s)
        (I8080_core.Events.to_text ev)
