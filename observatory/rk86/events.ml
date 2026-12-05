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
  hrq : bool option;
  hlda : bool option;
  dack : int option;
  tc : bool option;
}

type t =
  | Cpu of { first : int option; cycle : int; ev : I8080_trace.Events.t }
  | Bus of Commits.out
  | Ppi of ppi
  | Dma of dma

let cycle = function
  | Cpu c -> c.cycle
  | Bus o -> Commits.cycle o
  | Ppi p -> p.cycle
  | Dma d -> d.cycle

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

let dma_value d =
  J.Obj
    [
      ("ev", J.Str "dma");
      ("cycle", J.Int d.cycle);
      ("hrq", flag d.hrq);
      ("hlda", flag d.hlda);
      ("dack", hex 1 d.dack);
      ("tc", flag d.tc);
    ]

let to_json = function
  | Bus o -> Some (J.to_string (bus_value o))
  | Ppi p -> Some (J.to_string (ppi_value p))
  | Dma d -> Some (J.to_string (dma_value d))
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

let dma_text d =
  Printf.sprintf "dma hrq=%s hlda=%s dack=%s tc=%s" (level d.hrq) (level d.hlda) (hexs 1 d.dack)
    (level d.tc)

let to_text = function
  | Bus o -> Some (Printf.sprintf "@%d %s" (Commits.cycle o) (bus_text o))
  | Ppi p -> Some (Printf.sprintf "@%d %s" p.cycle (ppi_text p))
  | Dma d -> Some (Printf.sprintf "@%d %s" d.cycle (dma_text d))
  | Cpu { first; cycle; ev } ->
      Option.map
        (fun s ->
          match first with
          | Some f -> Printf.sprintf "@%d-%d %s" f cycle s
          | None -> Printf.sprintf "@%d %s" cycle s)
        (I8080_trace.Events.to_text ev)
