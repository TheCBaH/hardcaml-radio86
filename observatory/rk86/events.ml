include Rk86_stream.Events

(* JSON, as the i8080 events: hwfrp's writer *)

module J = Hwfrp_sinks.Json

let clock c = J.Int (Rk86_clock.to_int c)

let header (b : Profile.binding) =
  J.to_string
    (J.Obj
       [
         ("format", J.Str "rk86-events/1"); ("binding", J.Str b.name); ("profile", J.Str Profile.id);
       ])

let hex w = function None -> J.Null | Some v -> J.Str (Printf.sprintf "0x%0*x" w v)
let flag = function None -> J.Null | Some b -> J.Bool b

let bus_value o =
  let ev name rest = J.Obj (("ev", J.Str name) :: ("cycle", clock (Commits.cycle o)) :: rest) in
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
          ("since", clock d.since);
          ("write", J.Bool d.write);
          ("addr", hex 4 d.addr);
          ("why", J.Str d.why);
        ]
  | Note n -> ev "bus_note" [ ("msg", J.Str n.msg) ]

let ppi_value (p : ppi) =
  J.Obj
    [
      ("ev", J.Str "ppi");
      ("cycle", clock p.cycle);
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
      ("cycle", clock d.cycle);
      ("drq", flag d.drq);
      ("hrq", flag d.hrq);
      ("hlda", flag d.hlda);
      ("dack", hex 1 d.dack);
      ("tc", flag d.tc);
    ]

let number = function None -> J.Null | Some n -> J.Int n

let crtc_value c =
  let ev name rest = J.Obj (("ev", J.Str name) :: ("cycle", clock (crtc_cycle c)) :: rest) in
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
           (J.Obj [ ("ev", J.Str "fetch"); ("cycle", clock f.cycle); ("addr", hex 4 (Some f.addr)) ]))
  | Reset_release r ->
      Some (J.to_string (J.Obj [ ("ev", J.Str "reset_release"); ("cycle", clock r.cycle) ]))
  | Unsupported u ->
      let devices = J.List (List.map (fun d -> J.Str d) (device_names u.devices)) in
      Some
        (J.to_string
           (J.Obj [ ("ev", J.Str "unsupported"); ("cycle", clock u.cycle); ("devices", devices) ]))
  | Action _ -> None
  | Cpu { first; cycle; ev } ->
      let at =
        ("cycle", clock cycle)
        :: Option.to_list (Option.map (fun c -> ("first_cycle", clock c)) first)
      in
      Option.map
        (function
          | J.Obj (kind :: rest) -> J.to_string (J.Obj ((kind :: at) @ rest)) | v -> J.to_string v)
        (I8080_trace.Events.to_value ev)
