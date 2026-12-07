module Events = Rk86_observe.Events
module Analysis = Rk86_observe.Analysis
module Raster = Rk86_observe.Raster
module Samples = Rk86_observe.Samples
module Session = Rk86_engine.Session
module Bundle = Rk86_engine.Bundle
module Decode = Rk86_engine.Decode

type measure = {
  clocks : int;
  wall_ns : int;
  rounds : int;
  keys : int;
  missed : int;
  scan_ns : int list;
  frame_ns : int list;
}

type headless = {
  cycle : int;
  frames : int;
  written : int;
  last : Raster.frame option;
  measure : measure;
}

let now_ns () = int_of_float (Unix.gettimeofday () *. 1e9)
let median = function [] -> 0 | l -> List.nth (List.sort compare l) (List.length l / 2)
let greatest = List.fold_left max 0

let summary ~engine m : Rk86_summary.t =
  {
    case = "console_loop_" ^ engine;
    counts =
      [
        ("clocks", m.clocks);
        ("frame_max_ns", greatest m.frame_ns);
        ("frame_p50_ns", median m.frame_ns);
        ("keys", m.keys);
        ("missed", m.missed);
        ("rounds", m.rounds);
        ("scan_max_ns", greatest m.scan_ns);
        ("scan_p50_ns", median m.scan_ns);
        ("wall_ns", m.wall_ns);
      ];
    matched = true;
    ranges = [];
  }

let rec mkdir_p dir =
  if not (Sys.file_exists dir) then begin
    mkdir_p (Filename.dirname dir);
    try Unix.mkdir dir 0o700 with Unix.Unix_error (EEXIST, _, _) -> ()
  end

let log_measure ~dir ~engine m =
  mkdir_p dir;
  Out_channel.with_open_gen
    [ Open_wronly; Open_creat; Open_append ]
    0o600
    (Filename.concat dir (engine ^ ".log"))
    (fun oc ->
      Printf.fprintf oc "loop: %d clocks in %d ns, %d rounds, %d clocks/s\n" m.clocks m.wall_ns
        m.rounds
        (m.clocks * 1_000_000_000 / max 1 m.wall_ns);
      Printf.fprintf oc "keys: %d measured, %d missed\n" m.keys m.missed;
      List.iteri
        (fun i s ->
          Printf.fprintf oc "key %d: scan %d ns, frame %s\n" i s
            (match List.nth_opt m.frame_ns i with Some f -> string_of_int f ^ " ns" | None -> "-"))
        m.scan_ns)

let screen_text (f : Raster.frame) = List.init f.rows (fun row -> Raster.line (Raster.codes f ~row))
let screen_hash f = I8080_trace.Sha256.hex (String.concat "\n" (screen_text f))
let max_files = 5_000

(* the cells' codes, which a blinking cursor does not change *)
let codes (c : Cells.t) = Array.map (fun (x : Cells.cell) -> (x.code, x.blank)) c.cells

let hex_digest () =
  let h = I8080_trace.Sha256.init () in
  let n = ref 0 in
  ( (fun evs ->
      List.iter
        (fun e ->
          match Events.to_text e with
          | Some s ->
              incr n;
              let b = Bytes.of_string (s ^ "\n") in
              I8080_trace.Sha256.feed h b 0 (Bytes.length b)
          | None -> ())
        evs),
    fun () -> (!n, I8080_trace.Sha256.finish h) )

module Make (E : Rk86_engine.Engine.S) = struct
  module L = Loop.Make (E)

  let write_file path text =
    Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_trunc ] 0o600 path (fun oc ->
        output_string oc text)

  let headless ?frames_dir l ~stop_at =
    Option.iter mkdir_p frames_dir;
    let last = ref None and written = ref 0 and shown = ref [] in
    let rounds = ref 0 in
    let start = now_ns () and cycle0 = L.cycle l in
    while L.cycle l < stop_at do
      let b = L.round ~stop_at l in
      incr rounds;
      List.iter
        (function
          | Analysis.Field (f : Raster.frame) when f.complete ->
              last := Some f;
              Option.iter
                (fun dir ->
                  let text = screen_text f in
                  if text <> !shown && !written < max_files then begin
                    shown := text;
                    write_file
                      (Filename.concat dir (Printf.sprintf "frame-%05d.txt" !written))
                      (String.concat "\n" (Raster.text f) ^ "\n");
                    incr written
                  end)
                frames_dir
          | _ -> ())
        b.records
    done;
    {
      cycle = L.cycle l;
      frames = L.frames l;
      written = !written;
      last = !last;
      measure =
        {
          clocks = L.cycle l - cycle0;
          wall_ns = now_ns () - start;
          rounds = !rounds;
          keys = 0;
          missed = 0;
          scan_ns = [];
          frame_ns = [];
        };
    }

  (* a key press under measurement: when the terminal gave it, and what the machine showed since *)
  type probe = {
    t0 : int;
    base : (int option * bool) array;
    mutable applied : bool;
    mutable scan : int option;
    mutable frame : int option;
  }

  let sees (events : Events.t list) =
    List.exists
      (function
        | Events.Ppi { write = false; port = Some 1; data = Some d; _ } -> d land 0xff <> 0xff
        | _ -> false)
      events

  let probe_bound_ns = 10_000_000_000

  let interactive ?(kitty = Term.Kitty.Auto) ?(on_save = fun _ -> Error "no session to save")
      ?(lenient = false) l ~measuring =
    let quit = ref false in
    let note = ref "" in
    let km = ref None in
    let tap_pressed = ref false in
    let prompt = ref None in
    let load path =
      let tape =
        match In_channel.with_open_bin path In_channel.input_all with
        | exception Sys_error e -> Error e
        | text -> Rk86.Tape.parse ~lenient text
      in
      match tape with
      | Error e -> note := "load failed: " ^ e
      | Ok t ->
          ignore (L.load l ~image:(Rk86.Tape.image t) ~entry:t.start);
          note := Printf.sprintf "loading %04X-%04X" t.start t.end_
    in
    (* whether the prompt took the event; a release still reaches the keys held before it *)
    let editing (ev : Term.Parser.event) =
      match (!prompt, ev) with
      | None, _ | Some _, Key (Release, _) -> false
      | Some text, _ ->
          (match Prompt.feed text ev with
          | Editing s ->
              prompt := Some s;
              note := "load: " ^ s ^ "_"
          | Done path ->
              prompt := None;
              load path
          | Cancelled ->
              prompt := None;
              note := "load: cancelled");
          true
    in
    let handle events =
      let km0 = Option.get !km in
      let km1, requests =
        List.fold_left
          (fun (k, acc) ev ->
            let k, outs = if editing ev then (k, []) else Keymap.feed k ev in
            ( k,
              acc
              @ List.filter_map
                  (function
                    | Keymap.Request r ->
                        (match r with Inject.Tap _ | Press _ -> tap_pressed := true | _ -> ());
                        Some r
                    | Command Quit ->
                        quit := true;
                        None
                    | Command Reset -> Some Inject.Reset
                    | Command Load ->
                        prompt := Some "";
                        note := "load: _";
                        None
                    | Command Speed ->
                        note := "speed: not yet";
                        None
                    | Command Save ->
                        (note :=
                           match on_save l with
                           | Ok m -> "saved " ^ m
                           | Error m -> "save failed: " ^ m);
                        None
                    | Cancelled ->
                        note := "Ctrl-]: no such command";
                        None
                    | Unsupported s ->
                        note := "no such key: " ^ s;
                        None)
                  outs ))
          (km0, []) events
      in
      km := Some km1;
      requests
    in
    Term.run ~kitty (fun term ->
        let early = ref (Term.settle term) in
        let releases = match Term.keys term with Some (Term.Kitty.Kitty _) -> true | _ -> false in
        km := Some (Keymap.create ~releases ());
        let screen = ref (Screen.create ()) in
        let drawn = ref ("", (0, 0)) in
        let probe = ref None in
        let scans = ref [] and frames = ref [] and keys = ref 0 and missed = ref 0 in
        let poll _ =
          let events = !early @ Term.poll term in
          early := [];
          tap_pressed := false;
          let requests = handle events in
          if measuring && !tap_pressed && !probe = None then
            probe :=
              Some
                {
                  t0 = now_ns ();
                  base = (match L.cells l with Some c -> codes c | None -> [||]);
                  applied = false;
                  scan = None;
                  frame = None;
                };
          requests
        in
        let start = now_ns () and cycle0 = L.cycle l in
        let rounds = ref 0 in
        let measure_round (b : L.batch) =
          match !probe with
          | None -> ()
          | Some p ->
              let now = now_ns () in
              if p.applied && p.scan = None && sees b.events then p.scan <- Some (now - p.t0);
              if p.applied && p.frame = None then
                if
                  List.exists
                    (function
                      | Analysis.Field (f : Raster.frame) -> (
                          match Cells.of_frame f with Some c -> codes c <> p.base | None -> false)
                      | _ -> false)
                    b.records
                then p.frame <- Some (now - p.t0);
              if (not p.applied) && Inject.sent (L.inject l) <> (0L, 0) then p.applied <- true;
              if (p.scan <> None && p.frame <> None) || now - p.t0 > probe_bound_ns then begin
                incr keys;
                (match (p.scan, p.frame) with
                | Some s, Some f ->
                    scans := s :: !scans;
                    frames := f :: !frames
                | _ -> incr missed);
                probe := None
              end
        in
        while (not !quit) && not (Term.eof term) do
          let b = L.round ~poll l in
          incr rounds;
          if measuring then measure_round b;
          ignore (Term.take_winch term);
          let rows, columns = Term.size term in
          let status =
            let ms = L.cycle l / 16_000 in
            let last =
              if !note <> "" then !note
              else match List.rev (L.notes l) with n :: _ -> Inject.note_to_string n | [] -> ""
            in
            Printf.sprintf " %d.%d s  %s  Ctrl-] q quit, r reset, l load, w save" (ms / 1000)
              (ms mod 1000 / 100)
              last
          in
          let fresh = L.take_fresh l in
          if fresh <> None || (status, (rows, columns)) <> !drawn then
            match L.cells l with
            | Some c ->
                let s, bytes = Screen.draw !screen ~rows ~columns ~status c in
                screen := s;
                drawn := (status, (rows, columns));
                Term.write term bytes
            | None -> ()
        done;
        if measuring then
          Some
            {
              clocks = L.cycle l - cycle0;
              wall_ns = now_ns () - start;
              rounds = !rounds;
              keys = !keys;
              missed = !missed;
              scan_ns = List.rev !scans;
              frame_ns = List.rev !frames;
            }
        else None)

  let replay ~tier bundle =
    let session = Bundle.session bundle in
    let image = Bundle.resolve bundle ~sha256:session.header.image in
    let watch = Rk86_observe.Observe.Watch.monitor in
    let d = Decode.create ~image ~resolve:(Bundle.resolve bundle) (Samples.header ~tier ~watch) in
    let feed, finish = hex_digest () in
    let failure = ref None in
    let on_batch data =
      if !failure = None then
        match Decode.batch d data with Ok o -> feed o.events | Error m -> failure := Some m
    in
    match Rk86_engine.Replay.run (module E) ~tier ~watch bundle ~on_batch with
    | Error m -> Error m
    | Ok { end_; _ } -> (
        match !failure with
        | Some m -> Error ("decode: " ^ m)
        | None ->
            feed (Decode.close d).events;
            let n, digest = finish () in
            Ok (end_, n, digest))
end
