(* One run of the monitor on the machine, the case go_break: from RESET to the prompt, the keys of a
   [G] command with a breakpoint, back to the prompt, and the field that shows it. The tests of the
   models that need the monitor share it. *)
module Analysis = Rk86_observe.Analysis
module Monitor = Rk86_observe.Monitor
module Raster = Rk86_observe.Raster
module Dma_feed = Rk86_observe.Dma_feed
module Vram = Rk86_observe.Vram
module Keyboard_model = Rk86_observe.Keyboard_model
module Bus_owner = Rk86_observe.Bus_owner

let case =
  match
    Rk86.Case.parse (In_channel.with_open_text "../cases/go_break.case" In_channel.input_all)
  with
  | Ok c -> c
  | Error e -> failwith e

type shown = {
  frame : Raster.frame;
  differs : int;  (** Rows unlike the video RAM as the field's end left it. *)
}

type run = {
  monitor : Monitor.out list;
  keys : Keyboard_model.out list;
  violations : int;  (** Of the bus owner model. *)
  fields : int;
  mismatched : int;  (** Rows of any field unlike what was fed for it. *)
  last : shown option;
  cursor : ((int * int) * int option) option;
      (** Of the last field that shows the cursor: where, and the cell the monitor has it at. *)
  memory : Monitor.t;  (** As the run's end left it. *)
}

type state = { models : Analysis.t; seen : run }

let record s (r : Analysis.record) =
  let seen = s.seen in
  let seen =
    match r with
    | Monitor o -> { seen with monitor = o :: seen.monitor }
    | Field frame ->
        let visible = Dma_feed.visible (Analysis.dma_feed s.models) in
        let differs = List.length (Vram.differences (Analysis.vram s.models) ~visible frame) in
        let cursor =
          match Raster.cursor frame with
          | None -> seen.cursor
          | Some at ->
              let byte = Monitor.byte (Analysis.monitor s.models) in
              let cell =
                match (byte 0x7600, byte 0x7601) with
                | Some l, Some h -> Some ((h lsl 8) lor l)
                | _ -> None
              in
              Some (at, cell)
        in
        { seen with fields = seen.fields + 1; last = Some { frame; differs }; cursor }
    | Field_check c -> { seen with mismatched = seen.mismatched + List.length c.mismatched }
    | Keyboard o -> { seen with keys = o :: seen.keys }
    | Bus_owner (Violation _) -> { seen with violations = seen.violations + 1 }
    | Dma_row _ | Vram_write _ | Bus_owner _ -> seen
  in
  { s with seen }

let step s e =
  let models, records = Analysis.step s.models e in
  List.fold_left record { s with models } records

let run =
  lazy
    (let ram = Rk86.Case.image case in
     let models = Analysis.init ~ram () in
     let seen =
       {
         monitor = [];
         keys = [];
         violations = 0;
         fields = 0;
         mismatched = 0;
         last = None;
         cursor = None;
         memory = Analysis.monitor models;
       }
     in
     let drive = (Rk86.Scenario.of_case ~name:"go_break" case).drive in
     let s, _ = Rig.observe ~ram ~init:{ models; seen } ~f:step (drive ?each:None) in
     let models, records = Analysis.finish s.models in
     let s = List.fold_left record { s with models } records in
     (* the screen of the monitor stays out of what the tests print *)
     let dir = Rig.private_directory "go_break" in
     Option.iter
       (fun l ->
         Out_channel.with_open_bin (Filename.concat dir "screen.txt") (fun oc ->
             List.iter (fun s -> output_string oc (s ^ "\n")) (Raster.text l.frame)))
       s.seen.last;
     {
       s.seen with
       monitor = List.rev s.seen.monitor;
       keys = List.rev s.seen.keys;
       memory = Analysis.monitor s.models;
     })

(* the monitor's records up to the first line input, and those from it on *)
let boot_and_after () =
  let rec split boot = function
    | (Monitor.Phase { phase = Line_input; _ } as p) :: rest -> (List.rev (p :: boot), rest)
    | o :: rest -> split (o :: boot) rest
    | [] -> failwith "no line input"
  in
  split [] (Lazy.force run).monitor
