module Analysis = Rk86_stream.Analysis
module Events = Rk86_stream.Events
module Observe = Rk86_stream.Observe

type t = {
  decoder : Observe.decoder;
  resolve : sha256:string -> string;
  mutable analysis : Analysis.t;
}

type snapshot = Observe.snapshot = {
  regs : I8080_core.Regs.t;
  pc : int;
  raw_pc : int option;
  cycle : Rk86_clock.t;
  epoch : int;
}

type out = { events : Events.t list; records : Analysis.record list }
type live_out = { controls : Events.t list; fields : Rk86_stream.Raster.frame list }

let create ?(image = "") ~resolve header =
  {
    decoder = Observe.of_samples ~snapshot:Fetch_accepted header;
    resolve;
    analysis = Analysis.init ~ram:(Rk86_spec.Ram.image image) ();
  }

let retier t header ~ram =
  {
    t with
    decoder = Observe.retier t.decoder header;
    analysis = Analysis.retier t.analysis ~ram:(Rk86_spec.Ram.image ram);
  }

(* the records of an event *)
let step t = function
  | Events.Action { marker = Load_done { sha256 }; _ } ->
      t.analysis <- Analysis.rebase t.analysis ~ram:(Rk86_spec.Ram.image (t.resolve ~sha256));
      []
  | e ->
      let a, records = Analysis.step t.analysis e in
      t.analysis <- a;
      records

let fold t events =
  (* not List.concat_map: under Melange it takes a frame of the stack for each event that gives no
     record *)
  let records = List.fold_left (fun acc e -> List.rev_append (step t e) acc) [] events in
  { events; records = List.rev records }

let batch t data =
  match Observe.decode t.decoder data with
  | Error m -> Error m
  | Ok (events, _) -> Ok (fold t events)

let live_batch t data =
  let controls = ref [] and fields = ref [] in
  let event e =
    List.iter (function Analysis.Field f -> fields := f :: !fields | _ -> ()) (step t e);
    match e with Events.Crtc (Scan _) -> () | _ -> controls := e :: !controls
  in
  Observe.live t.decoder data
    ~settled:(fun () -> Analysis.settled t.analysis)
    ~scan:(fun s -> t.analysis <- Analysis.scan t.analysis s)
    ~event
  |> Result.map (fun (_ : int) -> { controls = List.rev !controls; fields = List.rev !fields })

let close t =
  let out = fold t (Observe.close t.decoder) in
  let a, records = Analysis.finish t.analysis in
  t.analysis <- a;
  { out with records = out.records @ records }

let analysis t = t.analysis
let snapshot t = Observe.snapshot t.decoder
