(* The console's screen against the reference (design 10.1, 8): the same case, with its keys delivered
   by the injector. Only verdicts are printed; the grids stay in memory. *)
module Events = Rk86_observe.Events
module Observe = Rk86_observe.Observe
module Analysis = Rk86_observe.Analysis
module Monitor = Rk86_observe.Monitor
module Raster = Rk86_observe.Raster
module Samples = Rk86_observe.Samples
open Rk86_console_lib

let getc = Harness.getc
let prompt_loop = 0xf86c
let columns = Rk86.Grid.columns
let rows = Rk86.Grid.rows

(* the code of the first line of every cell, as {!Rk86.Capture} takes it; -1 where none was scanned *)
let grid (f : Raster.frame) =
  Array.init (rows * columns) (fun k ->
      match Raster.scan f ~row:(k / columns) ~line:1 ~column:(k mod columns) with
      | Some { char = Some c; _ } -> c
      | _ -> -1)

let geometry (f : Raster.frame) = f.complete && f.rows = rows && f.lines = 10 && f.columns = columns
let differences a b = List.length (Rk86.Grid.differences a b)
let ascii s = List.init (String.length s) (fun k -> Some (Char.code s.[k]))

module Make (E : Rk86_engine.Engine.S) = struct
  module H = Harness.Make (E)

  let fail fmt = Printf.ksprintf failwith fmt

  let screen ?(fields = 3) ?(limit = 8_000_000) ~name (case : Rk86.Case.t) =
    if case.checkpoint <> Prompt then invalid_arg "Gate.screen: a case that ends at the prompt";
    let reference = (Rk86.Capture.run case).selected in
    if List.length (List.sort_uniq compare (Array.to_list reference)) < 3 then
      fail "%s: the reference screen is blank" name;
    let keys = List.map (fun (k : Rk86.Case.key) -> Inject.key k.name) case.keys in
    let n = List.length keys in
    let watch = Observe.Watch.monitor @ (prompt_loop :: Option.to_list case.entry) in
    let h = H.create ~tier:Full ~watch ~image:(Rk86.Case.image case) () in
    List.iter (fun k -> H.request h (Tap k)) keys;
    (* what the batches show, as they come *)
    let fills = ref [] and frames = ref [] in
    let prompt = ref None
    and checkpoint = ref None
    and entered = ref false
    and returned = ref false in
    let pressed = ref 0 in
    let observe (events : Events.t list) =
      List.iter
        (function
          | Events.Crtc (Fill { cycle; field; _ }) ->
              fills := (Rk86_clock.to_int cycle, field) :: !fills
          | Fetch { cycle; addr } when Rk86_clock.to_int cycle >= !pressed ->
              let cycle = Rk86_clock.to_int cycle in
              if addr = prompt_loop && !prompt = None then prompt := Some cycle
              else if addr = getc && !prompt <> None && !checkpoint = None then
                checkpoint := Some cycle
              else if Some addr = case.entry then entered := true
          | _ -> ())
        events;
      List.iter
        (function
          | Analysis.Field f -> frames := f :: !frames
          | Monitor (Phase { phase = Breakpoint_return _; cycle })
            when Rk86_clock.to_int cycle >= !pressed ->
              returned := true
          | _ -> ())
        h.batch_records
    in
    let advance () = observe (H.advance h) in
    (* the keys, and the first wait for a key after the prompt that follows the last *)
    if n > 0 then begin
      while List.length (H.accepted h) < n do
        if H.cycle h > 60_000_000 then fail "%s: the keys were not all taken" name;
        advance ()
      done;
      pressed := List.nth (H.presses h) (n - 1);
      (* what came in the batches so far is before the press, or in the batch that took the key *)
      prompt := None;
      checkpoint := None
    end;
    let bound = H.cycle h + limit + 60_000_000 in
    while !checkpoint = None do
      if H.cycle h > bound then fail "%s: no wait for a key after the prompt" name;
      advance ()
    done;
    let checkpoint = Option.get !checkpoint in
    if case.entry <> None && not !entered then fail "%s: the program was not entered" name;
    if case.entry <> None && not !returned then fail "%s: no return from the breakpoint" name;
    (* the release of the last key *)
    let up =
      List.fold_left
        (fun m ({ cycle; action } : Rk86_engine.Session.line) ->
          let cycle = Rk86_clock.to_int cycle in
          match action with
          | Keys { keys = 0L; modifiers = 0 } when cycle > !pressed -> max m cycle
          | _ -> m)
        0 (H.actions h)
    in
    if n > 0 && up = 0 then fail "%s: the last key was not released" name;
    let cutoff = max checkpoint up in
    (* the field being filled at the cutoff, and the first that follows it *)
    let filling_at_cutoff () =
      List.find_map (fun (c, field) -> if c <= cutoff then Some field else None) !fills
    in
    let selected () =
      let filling = filling_at_cutoff () in
      List.find_map
        (fun (c, field) -> if c > cutoff && Some field <> filling then Some field else None)
        (List.rev !fills)
    in
    let bound = H.cycle h + limit in
    while selected () = None do
      if H.cycle h > bound then fail "%s: no field after the cutoff" name;
      advance ()
    done;
    let first = Option.get (Option.get (selected ())) in
    let wanted = List.init fields (fun k -> first + k) in
    let have () =
      List.filter_map
        (fun f ->
          List.find_opt (fun (fr : Raster.frame) -> fr.field = Some f) !frames
          |> Option.map (fun fr -> (f, fr)))
        wanted
    in
    let bound = H.cycle h + limit in
    while List.length (have ()) < fields do
      if H.cycle h > bound then fail "%s: the fields after the cutoff did not complete" name;
      advance ()
    done;
    List.iter
      (fun (f, fr) ->
        if not (geometry fr) then fail "%s: field %d is not a complete 30x10x78 frame" name f;
        let d = differences (grid fr) reference in
        if d <> 0 then fail "%s: field %d differs from the reference in %d cells" name f d)
      (have ());
    Printf.printf "%s: the grid equals the reference's over %d fields\n" name fields

  module Fixture = Rk86_engine_fixture.Fixture

  let entry = 0

  (* a program of our own is loaded into the running machine and started from the monitor: its
     marker is on the screen after the keys are taken, and was not before *)
  let cold_load () =
    let name = "cold load" in
    let watch = Observe.Watch.monitor @ [ entry ] in
    let h = H.create ~tier:Console ~watch () in
    H.run_until h (fun h -> H.cycle h >= 100_001);
    H.request h (Load { sha256 = Fixture.program_sha; entry });
    H.type_text h (Printf.sprintf "G%X\n" entry);
    let shown = ref [] and frames = ref 0 in
    let row = Fixture.marker_addr - Rk86_observe.Vram.base in
    let row, column = (row / Rk86_observe.Vram.columns, row mod Rk86_observe.Vram.columns) in
    let observe () =
      ignore (H.advance h);
      List.iter
        (function
          | Analysis.Field (f : Raster.frame) when geometry f ->
              incr frames;
              let cells =
                Array.to_list
                  (Array.sub (Raster.codes f ~row) column (String.length Fixture.marker))
              in
              if cells = ascii Fixture.marker then shown := Rk86_clock.to_int f.cycle :: !shown
          | _ -> ())
        h.batch_records
    in
    let keys = String.length "G0\n" in
    while List.length (H.accepted h) < keys do
      if H.cycle h > 30_000_000 then fail "%s: the keys were not taken" name;
      observe ()
    done;
    let launch = (fun (c, _, _) -> c) (List.nth (H.accepted h) (keys - 1)) in
    let before = !frames in
    if before = 0 then fail "%s: no complete frame before the launch" name;
    if !shown <> [] then fail "%s: the marker is on the screen before the keys were taken" name;
    let bound = H.cycle h + 3_000_000 in
    while !shown = [] do
      if H.cycle h > bound then fail "%s: the marker never appeared" name;
      observe ()
    done;
    if not (List.exists (fun c -> c > launch) (H.fetches h entry)) then
      fail "%s: no fetch at the entry after the launch" name;
    Printf.printf
      "%s: %d frames of the monitor, then the program's marker, after the fetch at its entry\n" name
      before
end
