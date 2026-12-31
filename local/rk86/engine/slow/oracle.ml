(* The rk86-js oracle (design 8): each game is launched with the schedule of rk86-js's screenshot tool
   (tools/screens.ts: G, the entry's hex digits and Enter from 1 s, each key down 50 ms and up 50 ms),
   scripted as keys in master clocks, and its screens at 6 s and 12 s are compared with the goldens
   of the submodule, read at run time, cell by cell as glyphs.

   The verdict of a game is a pass only with the launch bytes taken in order, the entry fetched and both
   screens equal. A launch key the monitor did not take is reported as [launch_failed]: our monitor's worst
   time to take a key (about 53 ms with the DMA) is longer than the 50 ms hold, so it is checked. *)
module Samples = Rk86_observe.Samples
module Events = Rk86_observe.Events
module Raster = Rk86_observe.Raster
module Decode = Rk86_engine.Decode
module Fixture = Rk86_engine_fixture.Fixture

let ms n = 16_000 * n
let launch_at = 1_000
let down = 50
let gap = 50
let golden_root = "thirdparty/rk86-js"
let seconds s = ms (1000 * s)

type game = { name : string; case : string; golden : string }

let games =
  [
    { name = "tetris1"; case = "local/rk86/cases/tetris1.case"; golden = "TETRIS1.RKR" };
    { name = "xonix"; case = "local/rk86/cases/xonix.case"; golden = "XONIX2.RKR" };
  ]

let fail fmt = Printf.ksprintf failwith fmt

let file path =
  match Rk86.Case.locate path with
  | Some f -> In_channel.with_open_bin f In_channel.input_all
  | None -> fail "%s: not found (the %s submodule is needed)" path golden_root

(* the case's tape: its image, entry and digest *)
let tape game =
  match Rk86.Case.parse (file game.case) with
  | Error e -> fail "%s: %s" game.case e
  | Ok c ->
      let t = Rk86.Case.tape_of (Option.get c.tape) in
      (Rk86.Tape.image t, t.start, snd (Option.get c.tape))

(* the keys of the launch, in rk86-js's order: G, the hex digits of the entry, Enter *)
let launch_keys entry =
  "G"
  :: List.init
       (String.length (Printf.sprintf "%X" entry))
       (fun k -> String.make 1 (Printf.sprintf "%X" entry).[k])
  @ [ "enter" ]

let key_down k = ms (launch_at + ((down + gap) * k))
let key_up k = key_down k + ms down
let bytes_of = function "enter" -> 0x0d | s -> Char.code s.[0]

(* the golden's screen: the rows of the text dump, one string per cell *)
let golden_cells ~game ~second =
  let text = file (Printf.sprintf "%s/tests/screens/%s/%ds.txt" golden_root game.golden second) in
  let lines = String.split_on_char '\n' text in
  let rows = List.filteri (fun i _ -> i >= 1 && i <= Rk86_observe.Vram.rows) lines in
  let cells row =
    let d = String.length row in
    let rec go i acc =
      if i >= d then List.rev acc
      else
        let u = String.get_utf_8_uchar row i in
        let n = Uchar.utf_decode_length u in
        go (i + n) (String.sub row i n :: acc)
    in
    let l = go 0 [] in
    Array.init Rk86_observe.Vram.columns (fun c -> Option.value ~default:" " (List.nth_opt l c))
  in
  Array.of_list (List.map cells rows)

(* the machine's screen: the last whole field of the run so far *)
let machine_cells = function
  | None -> fail "no whole field"
  | Some (f : Raster.frame) ->
      Array.init Rk86_observe.Vram.rows (fun row ->
          let codes = Raster.codes f ~row in
          Array.init Rk86_observe.Vram.columns (fun c ->
              match codes.(c) with
              | Some code -> Rk86_console_lib.Glyphs.of_code (Some code)
              | None -> "?"))

let differences a b =
  let n = ref [] in
  Array.iteri
    (fun r row ->
      Array.iteri
        (fun c cell ->
          let other = if r < Array.length b then b.(r).(c) else " " in
          if cell <> other then n := (r, c) :: !n)
        row)
    a;
  List.rev !n

(* the engine over the launch: the bytes the monitor takes, the entry's fetch *)
let launch (module E : Rk86_engine.Engine.S) ~image ~entry ~keys =
  let taken =
    match Rk86_observe.Observe.Watch.monitor with [ _; b; _; _; _ ] -> b | _ -> assert false
  in
  let watch = Rk86_observe.Observe.Watch.monitor @ [ entry ] in
  let e = E.create ~tier:Full ~watch ~images:Fixture.images ~image () in
  let d = Decode.create ~image ~resolve:Fixture.images (E.header e) in
  let feed, _ = Fixture.fold_decode d in
  let bytes = ref [] and entered = ref None in
  let observe events =
    List.iter
      (function
        | Events.Fetch { cycle; addr } when addr = taken ->
            let m = Rk86_observe.Analysis.monitor (Decode.analysis d) in
            bytes := Option.value ~default:(-1) (Rk86_observe.Monitor.byte m 0x7609) :: !bytes;
            ignore cycle
        | Events.Fetch { cycle; addr }
          when addr = entry && !entered = None
               && Rk86_clock.to_int cycle > key_down (List.length keys - 1) ->
            entered := Some cycle
        | _ -> ())
      events
  in
  let run_to c =
    while Rk86_clock.to_int (E.cycle e) < c do
      observe (feed (E.run e ~clocks:(min 4_000 (c - Rk86_clock.to_int (E.cycle e))) ()))
    done
  in
  List.iteri
    (fun k name ->
      run_to (key_down k);
      E.apply e (Keys { keys = Fixture.key name; modifiers = 0 });
      run_to (key_up k);
      E.apply e (Keys { keys = 0L; modifiers = 0 }))
    keys;
  run_to (key_up (List.length keys - 1) + ms 400);
  E.close e;
  (List.rev !bytes, !entered)

(* the screens at the checkpoints *)
let screens (module E : Rk86_engine.Engine.S) ~image ~keys =
  let e = E.create ~tier:Console ~images:Fixture.images ~image () in
  let d = Decode.create ~image ~resolve:Fixture.images (E.header e) in
  let last = ref None in
  let take (o : Decode.out) =
    List.iter
      (function
        | Events.Unsupported { cycle; devices } ->
            fail "unmodelled %s used at clock %s"
              (String.concat "," (Events.device_names devices))
              (Rk86_clock.to_string cycle)
        | _ -> ())
      o.events;
    List.iter
      (function Rk86_observe.Analysis.Field f when f.complete -> last := Some f | _ -> ())
      o.records
  in
  let batch s = match Decode.batch d s with Ok o -> take o | Error m -> fail "decode: %s" m in
  let run_to c =
    while Rk86_clock.to_int (E.cycle e) < c do
      batch (E.run e ~clocks:(min 250_000 (c - Rk86_clock.to_int (E.cycle e))) ())
    done
  in
  List.iteri
    (fun k name ->
      run_to (key_down k);
      E.apply e (Keys { keys = Fixture.key name; modifiers = 0 });
      run_to (key_up k);
      E.apply e (Keys { keys = 0L; modifiers = 0 }))
    keys;
  List.map
    (fun second ->
      run_to (seconds second);
      (second, !last))
    [ 6; 12 ]
  |> fun l ->
  E.close e;
  l

let verdict ~game ((module E : Rk86_engine.Engine.S) as engine) =
  let image, entry, digest = tape game in
  let program = file (Printf.sprintf "%s/static/files/%s" golden_root game.golden) in
  if I8080_trace.Sha256.hex program <> digest then
    fail "%s: %s is not the program of the case" game.name game.golden;
  let keys = launch_keys entry in
  let wanted = List.map bytes_of keys in
  let taken, entered = launch engine ~image ~entry ~keys in
  let launch_ok = taken = wanted && entered <> None in
  let shots = screens engine ~image ~keys in
  let results =
    List.map
      (fun (second, field) ->
        let a = machine_cells field and b = golden_cells ~game ~second in
        (second, differences a b))
      shots
  in
  (launch_ok, taken = wanted, entered <> None, results)

let run () =
  let engine = snd Runs.batched in
  let failed = ref false in
  List.iter
    (fun game ->
      let t0 = Unix.gettimeofday () in
      let launch_ok, bytes_ok, entry_ok, results = verdict ~game engine in
      let screens_ok = List.for_all (fun (_, d) -> d = []) results in
      Printf.printf "oracle %s: launch bytes %s, entry %s%s, %s (%.1f s)\n%!" game.name
        (if bytes_ok then "in order" else "wrong")
        (if entry_ok then "fetched" else "not fetched")
        (if launch_ok then "" else ", launch_failed")
        (String.concat ", "
           (List.map
              (fun (s, d) ->
                Printf.sprintf "%d s: %s" s
                  (if d = [] then "equal"
                   else
                     Printf.sprintf "%d cells differ, from %s" (List.length d)
                       (String.concat " "
                          (List.filteri
                             (fun i _ -> i < 6)
                             (List.map (fun (r, c) -> Printf.sprintf "%d,%d" r c) d)))))
              results))
        (Unix.gettimeofday () -. t0);
      if not (launch_ok && screens_ok) then failed := true)
    games;
  if !failed then exit 1
