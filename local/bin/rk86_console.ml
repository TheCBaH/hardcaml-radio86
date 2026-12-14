module Console_term = Rk86_console_lib.Term
open Cmdliner
module Out_root = Rk86_live.Out_root
module Private = Rk86_engine.Private
module Samples = Rk86_observe.Samples

type engine = Cyclesim | C | Verilator | Batched

let built =
  [ ("cyclesim", Cyclesim); ("c", C); ("verilator", Verilator) ]
  @ if Batched.engine = None then [] else [ ("batched", Batched) ]

let name_of engine = fst (List.find (fun (_, e) -> e = engine) (("batched", Batched) :: built))
let native = function Cyclesim -> false | C | Verilator | Batched -> true

let engine_module : engine -> (module Rk86_engine.Engine.S) option = function
  | Cyclesim -> Some (module Rk86_engine.Cyclesim_engine)
  | C -> Some (module Rk86_engine_c)
  | Verilator -> Some (module Rk86_engine_verilator)
  | Batched -> Batched.engine

let out =
  Arg.(
    value
    & opt (some string) None
    & info [ "out" ] ~docv:"DIR"
        ~doc:"The output root, else $(b,RK86_OUT), else the repository's out.")

let engine =
  let names = String.concat ", " (List.map fst built) in
  Arg.(
    value
    & opt (enum (("batched", Batched) :: built)) Cyclesim
    & info [ "engine" ] ~docv:"ENGINE" ~doc:(Printf.sprintf "The engine: one of %s." names))

let check_env =
  Arg.(
    value & flag
    & info [ "check-env" ] ~doc:"Check the environment the engine needs, and exit before it starts.")

let print_out_root =
  Arg.(
    value & flag
    & info [ "print-out-root" ] ~doc:"Print the absolute output root and exit; for the launcher.")

let refuse message =
  prerr_endline message;
  2

(* Core reads TMPDIR when it starts, so a native backend can only be refused, never redirected *)
let environment ~out engine =
  match engine_module engine with
  | None -> Error "batched engine not built"
  | Some _ when native engine ->
      Result.map ignore (Private.check_tmpdir ~private_tree:(Out_root.private_tree ?out ()))
  | Some _ -> Ok ()

(* the options every command has: the launcher asks them of any command line *)
let guarded ~out ~engine ~check_env ~print_out_root f =
  if print_out_root then begin
    print_endline (Out_root.resolve ?out ());
    0
  end
  else
    match environment ~out engine with
    | Error m -> refuse m
    | Ok () ->
        if check_env then begin
          print_endline "rk86_console: environment ok";
          0
        end
        else f ()

let headless =
  Arg.(
    value & flag
    & info [ "headless" ]
        ~doc:"No terminal: run a session, or $(b,--clocks) clocks, and print a verdict.")

let session_file =
  Arg.(
    value
    & opt (some file) None
    & info [ "session" ] ~docv:"FILE"
        ~doc:"A session log to run, its images given with $(b,--image); $(b,--headless) only.")

let bundle_path =
  Arg.(
    value
    & opt (some file) None
    & info [ "bundle" ] ~docv:"DIR|TAR"
        ~doc:"A session bundle to run, a directory or a tar archive; $(b,--headless) only.")

let image_files =
  Arg.(
    value & opt_all file []
    & info [ "image" ] ~docv:"FILE"
        ~doc:
          "An image of 32 KiB or less, loaded into the RAM before the machine starts (the first), \
           and known by its digest to a session.")

let frames_dir =
  Arg.(
    value
    & opt (some string) None
    & info [ "frames-dir" ] ~docv:"PRIVATE"
        ~doc:"Where $(b,--headless) writes the screens, a directory under the private output tree.")

let print_text =
  Arg.(
    value & flag
    & info [ "print-text" ]
        ~doc:"$(b,--headless) prints the last screen; refused when $(b,CI) is set.")

let record =
  Arg.(
    value
    & opt (some string) None
    & info [ "record" ] ~docv:"DIR"
        ~doc:
          "Save the session as a bundle when it ends: a name under the private output tree, or a \
           path.")

let load_file =
  Arg.(
    value
    & opt (some file) None
    & info [ "load" ] ~docv:"FILE"
        ~doc:
          "An RK86 tape image: the initial image of the machine, zero-filled with its payload, and \
           $(b,G) its start typed to the monitor once it waits for a key.")

let lenient =
  Arg.(
    value & flag
    & info [ "lenient" ] ~doc:"$(b,--load) and Ctrl-] l accept bytes after the tape's trailer.")

let kitty =
  Arg.(
    value
    & opt
        (enum [ ("auto", Console_term.Kitty.Auto); ("on", On); ("off", Off) ])
        Console_term.Kitty.Auto
    & info [ "kitty" ] ~docv:"MODE"
        ~doc:"The kitty keyboard protocol: $(b,auto), $(b,on) or $(b,off).")

let measure =
  Arg.(
    value & flag
    & info [ "measure" ]
        ~doc:
          "Measure the loop: input latency and whole-loop throughput, logged privately and \
           summarised.")

let speed =
  Arg.(
    value
    & opt
        (enum
           [ ("100", Rk86_console_lib.Pacer.Real); ("x2", Times 2); ("x4", Times 4); ("max", Max) ])
        Rk86_console_lib.Pacer.Real
    & info [ "speed" ] ~docv:"SPEED"
        ~doc:
          "The speed to start at: $(b,100) (percent of real time), $(b,x2), $(b,x4) or $(b,max). \
           Ctrl-] s cycles it.")

let typed =
  Arg.(
    value & opt_all string []
    & info [ "type" ] ~docv:"TEXT"
        ~doc:"Text typed to the monitor from the start; a newline is Enter.")

type policy = Auto | Monitor_keys | Game_keys

let policy =
  Arg.(
    value
    & opt (enum [ ("auto", Auto); ("monitor", Monitor_keys); ("game", Game_keys) ]) Auto
    & info [ "policy" ] ~docv:"POLICY"
        ~doc:
          "The key policy: $(b,auto) (the monitor's, and the game's once a launch has started a \
           program), $(b,monitor) (never the game's by itself) or $(b,game) (from the start; not \
           with $(b,--load) or $(b,--type), which type to the monitor). Ctrl-] g changes it.")

let play =
  Arg.(
    value & opt_all string []
    & info [ "play" ] ~docv:"KEY@MS[+HOLD]"
        ~doc:
          "A key pressed at emulated millisecond MS from RESET and released HOLD ms later (100): a \
           key of a program that reads the keyboard itself, so after the launch has started it. \
           Names are those of the RK86's keys, $(b,left), $(b,f1), $(b,space), $(b,1).")

let clocks_run =
  Arg.(
    value & opt int 16_000_000
    & info [ "clocks" ] ~docv:"N" ~doc:"Master clocks to run from RESET when there is no session.")

let read_file path = In_channel.with_open_bin path In_channel.input_all

let image_table files =
  let table = Hashtbl.create 4 in
  List.iter
    (fun f ->
      let c = read_file f in
      Hashtbl.replace table (Rk86_engine.Session.digest c) c)
    files;
  fun ~sha256 ->
    match Hashtbl.find_opt table sha256 with
    | Some c -> c
    | None -> invalid_arg ("no image " ^ sha256)

let with_failure f =
  match f () with
  | exception Private.Failed log ->
      prerr_endline (Private.failure_line log);
      1
  | exception Unix.Unix_error (ENOTTY, _, _) ->
      refuse "rk86_console: stdin is not a terminal (--headless runs without one)"
  | code -> code

let under_private ~out path =
  let tree = Out_root.private_tree ?out () in
  let abs = if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path else path in
  let parts = String.split_on_char '/' abs in
  (not (List.mem ".." parts))
  && String.length abs > String.length tree
  && String.sub abs 0 (String.length tree + 1) = tree ^ "/"
  || abs = tree

let bundle_directory ~out name =
  if String.contains name '/' then name
  else Rk86_engine.Bundle.directory ~private_tree:(Out_root.private_tree ?out ()) ~name

let key_of_text text =
  let keys =
    List.init (String.length text) (fun i ->
        match text.[i] with
        | '\n' -> Some (Rk86_console_lib.Inject.key "enter")
        | c -> Rk86_console_lib.Keymap.key_of_char (Char.code c))
  in
  if List.mem None keys then None else Some (List.filter_map Fun.id keys)

(* the requests of a --play: a press and its release, at their clocks *)
let play_script spec =
  let fail () = Error (Printf.sprintf "--play %s: KEY@MS[+HOLD] with a key of the RK86" spec) in
  match String.split_on_char '@' spec with
  | [ name; times ] -> (
      let ms_of = int_of_string_opt in
      let at, hold =
        match String.split_on_char '+' times with
        | [ a ] -> (ms_of a, Some 100)
        | [ a; h ] -> (ms_of a, ms_of h)
        | _ -> (None, None)
      in
      let name =
        List.find_opt (fun n -> Rk86.Keyboard.find n <> None) [ name; String.uppercase_ascii name ]
      in
      match (name, at, hold) with
      | Some name, Some at, Some hold when at >= 0 && hold > 0 ->
          let k = Rk86_console_lib.Inject.key name in
          Ok
            [
              (Rk86_console_lib.Inject.ms at, Rk86_console_lib.Inject.Press k);
              (Rk86_console_lib.Inject.ms (at + hold), Release k);
            ]
      | _ -> fail ())
  | _ -> fail ()

let write_summaries ~out ~engine m =
  Rk86_console_lib.Driver.log_measure ~dir:(Out_root.private_directory ?out "measure") ~engine m;
  match
    Rk86_summary.write ~out:(Out_root.resolve ?out ()) (Rk86_console_lib.Driver.summary ~engine m)
  with
  | Ok () -> 0
  | Error m -> refuse ("rk86_console: " ^ m)

(* the image of a tape and the keys that start it, or why not *)
let tape_launch ~lenient ~images ~session ~bundle file =
  if images <> [] || session <> None || bundle <> None then
    Error "--load is an alternative to --image, --session and --bundle"
  else
    match Rk86.Tape.parse ~lenient (read_file file) with
    | Error e -> Error (Printf.sprintf "%s: %s" file e)
    | Ok t ->
        List.iter (Printf.eprintf "rk86_console: %s: warning: %s\n%!" file) t.warnings;
        Ok (Rk86.Tape.image t, Rk86_console_lib.Inject.launch_keys t.start)

let console out engine headless session bundle images load_file lenient frames_dir print_text record
    kitty speed measure typed policy play clocks check_env print_out_root =
  guarded ~out ~engine ~check_env ~print_out_root (fun () ->
      let played = List.map play_script play in
      match
        Option.map (tape_launch ~lenient ~images ~session ~bundle) load_file
        |> Option.value ~default:(Ok ("", []))
      with
      | Error e -> refuse ("rk86_console: " ^ e)
      | Ok _ when policy = Game_keys && (load_file <> None || typed <> []) ->
          refuse "rk86_console: --policy game is for a guest that is not typed to"
      | Ok _ when List.exists Result.is_error played ->
          refuse
            (List.find_map (function Error e -> Some ("rk86_console: " ^ e) | Ok _ -> None) played
            |> Option.get)
      | Ok (tape_image, launch) ->
          let config = { Rk86_console_lib.Inject.default with game_on_launch = policy = Auto } in
          let (module E) = Option.get (engine_module engine) in
          let module D = Rk86_console_lib.Driver.Make (E) in
          let module L = Rk86_console_lib.Loop.Make (E) in
          let name = name_of engine in
          let script l =
            if policy = Game_keys then L.request l (Policy Game);
            if launch <> [] then L.request l (Start launch);
            List.iter
              (function
                | Ok keys ->
                    List.iter
                      (fun (at, r) -> L.script l ~at:(Rk86_clock.of_int at) (Request r))
                      keys
                | Error _ -> ())
              played
          in
          let save l ~dir = Rk86_engine.Bundle.save ~dir (L.session l) ~images:(L.images l) in
          let finish l m =
            let code =
              match record with
              | None -> 0
              | Some r -> (
                  match save l ~dir:(bundle_directory ~out r) with
                  | Ok () -> 0
                  | Error e -> refuse ("rk86_console: " ^ e))
            in
            match m with Some m when code = 0 -> write_summaries ~out ~engine:name m | _ -> code
          in
          with_failure (fun () ->
              if not headless then
                begin if session <> None || bundle <> None || frames_dir <> None || print_text then
                  refuse
                    "rk86_console: --session, --bundle, --frames-dir and --print-text need \
                     --headless"
                else
                  let image =
                    if load_file <> None then tape_image
                    else match images with f :: _ -> read_file f | [] -> ""
                  in
                  if native engine then
                    Printf.eprintf
                      "rk86_console: starting the %s engine; a native build can take minutes\n%!"
                      name;
                  let l = L.create ~adaptive:false ~config ~image ~images:(image_table images) () in
                  script l;
                  List.iter
                    (fun t ->
                      match key_of_text t with
                      | Some keys -> List.iter (fun k -> L.request l (Tap k)) keys
                      | None ->
                          prerr_endline "rk86_console: --type has a character the RK86 cannot type")
                    typed;
                  let saved = ref 0 in
                  let on_save l =
                    incr saved;
                    let n = Printf.sprintf "console-%d-%d" (int_of_float (Unix.time ())) !saved in
                    match save l ~dir:(bundle_directory ~out n) with
                    | Ok () -> Ok n
                    | Error e -> Error e
                  in
                  let m = D.interactive ~kitty ~on_save ~lenient ~speed l ~measuring:measure in
                  let code = finish l m in
                  Printf.printf "rk86_console: ended at %d ms of the machine\n"
                    (Rk86_clock.to_int (L.cycle l) / 16_000);
                  code
                end
              else if print_text && Sys.getenv_opt "CI" <> None then
                refuse "rk86_console: --print-text is refused when CI is set"
              else if match frames_dir with Some d -> not (under_private ~out d) | None -> false
              then refuse "rk86_console: --frames-dir must be under the private output tree"
              else
                let loaded =
                  match (bundle, session) with
                  | Some _, Some _ -> Error "--session and --bundle are alternatives"
                  | Some dir, None -> Result.map Option.some (Rk86_engine.Bundle.open_ dir)
                  | None, Some file ->
                      Result.map Option.some (Rk86_engine.Bundle.of_files ~session:file ~images)
                  | None, None -> Ok None
                in
                match loaded with
                | Error e -> refuse ("rk86_console: " ^ e)
                | Ok b ->
                    let image, resolve, lines =
                      match b with
                      | Some b ->
                          let s = Rk86_engine.Bundle.session b in
                          ( Rk86_engine.Bundle.resolve b ~sha256:s.header.image,
                            Rk86_engine.Bundle.resolve b,
                            s.lines )
                      | None ->
                          ( (if load_file <> None then tape_image
                             else match images with f :: _ -> read_file f | [] -> ""),
                            image_table images,
                            [] )
                    in
                    let l = L.create ~config ~image ~images:resolve () in
                    script l;
                    let stop_at = ref (Rk86_clock.of_int clocks) in
                    List.iter
                      (fun ({ cycle; action } : Rk86_engine.Session.line) ->
                        match action with
                        | Stop -> stop_at := cycle
                        | a -> L.script l ~at:cycle (Action a))
                      lines;
                    let bad = ref false in
                    List.iter
                      (fun t ->
                        match key_of_text t with
                        | Some keys -> List.iter (fun k -> L.request l (Tap k)) keys
                        | None -> bad := true)
                      typed;
                    if !bad then refuse "rk86_console: --type has a character the RK86 cannot type"
                    else
                      let r = D.headless ?frames_dir l ~stop_at:!stop_at in
                      Printf.printf
                        "headless: %s clocks, %d frames, %d written, %d key lines, screen %s\n"
                        (Rk86_clock.to_string r.cycle) r.frames r.written
                        (List.length
                           (List.filter
                              (fun (x : Rk86_engine.Session.line) ->
                                match x.action with Keys _ -> true | _ -> false)
                              (L.lines l)))
                        (match r.last with
                        | Some f -> Rk86_console_lib.Driver.screen_hash f
                        | None -> "none");
                      (match (print_text, r.last) with
                      | true, Some f ->
                          List.iter print_endline (Rk86_console_lib.Driver.screen_text f)
                      | _ -> ());
                      finish l (if measure then Some r.measure else None)))

let tier =
  Arg.(
    value
    & opt (enum [ ("full", Samples.Full); ("console", Samples.Console) ]) Samples.Console
    & info [ "tier" ] ~docv:"TIER" ~doc:"The sample tier: $(b,full) or $(b,console).")

let clocks =
  Arg.(
    value & opt int 16_000_000 & info [ "clocks" ] ~docv:"N" ~doc:"Master clocks to run from RESET.")

let bench out engine tier clocks check_env print_out_root =
  guarded ~out ~engine ~check_env ~print_out_root (fun () ->
      let (module E : Rk86_engine.Engine.S) = Option.get (engine_module engine) in
      match Rk86_engine.Bench.run (module E) ~tier ~clocks with
      | exception Private.Failed log ->
          prerr_endline (Private.failure_line log);
          1
      | result -> (
          let engine_clocks, clocks_s, records_s = Rk86_engine.Bench.rates result in
          Printf.printf
            "%s %s: %d clocks, %.0f clocks/s of the engine, %.0f with decoding, %.0f records/s\n"
            (name_of engine)
            (Rk86_engine.Bench.tier_name tier)
            result.clocks engine_clocks clocks_s records_s;
          let summary = Rk86_engine.Bench.summary ~engine:(name_of engine) ~tier result in
          match Rk86_summary.write ~out:(Out_root.resolve ?out ()) summary with
          | Ok () -> 0
          | Error m -> refuse ("rk86_console: " ^ m)))

let replay out engine tier session bundle images check_env print_out_root =
  guarded ~out ~engine ~check_env ~print_out_root (fun () ->
      let (module E) = Option.get (engine_module engine) in
      let module D = Rk86_console_lib.Driver.Make (E) in
      with_failure (fun () ->
          let loaded =
            match (bundle, session) with
            | Some _, None -> Rk86_engine.Bundle.open_ (Option.get bundle)
            | None, Some file -> Rk86_engine.Bundle.of_files ~session:file ~images
            | _ -> Error "one of --session and --bundle"
          in
          match loaded with
          | Error e -> refuse ("rk86_console: " ^ e)
          | Ok b -> (
              match D.replay ~tier b with
              | Error e -> refuse ("rk86_console: " ^ e)
              | Ok (end_, events, digest) ->
                  Printf.printf "replay: ended at %s, %d events, sha256 %s\n"
                    (Rk86_clock.to_string end_) events digest;
                  0)))

let replay_cmd =
  Cmd.v
    (Cmd.info "replay" ~doc:"A session log run exactly as logged, with no injector.")
    Term.(
      const replay $ out $ engine $ tier $ session_file $ bundle_path $ image_files $ check_env
      $ print_out_root)

let bench_cmd =
  Cmd.v
    (Cmd.info "bench" ~doc:"The throughput of an engine from RESET, with its summary.")
    Term.(const bench $ out $ engine $ tier $ clocks $ check_env $ print_out_root)

let () =
  exit
    (Cmd.eval'
       (Cmd.group
          ~default:
            Term.(
              const console $ out $ engine $ headless $ session_file $ bundle_path $ image_files
              $ load_file $ lenient $ frames_dir $ print_text $ record $ kitty $ speed $ measure
              $ typed $ policy $ play $ clocks_run $ check_env $ print_out_root)
          (Cmd.info "rk86_console" ~doc:"The Radio-86RK in a terminal.")
          [ bench_cmd; replay_cmd ]))
