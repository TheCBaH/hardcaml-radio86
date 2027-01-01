(* The native driver of the call scripts, over the shared library of the batched engine. *)
open Ctypes
module Abi = Rk86_engine_batched.Abi
module Clock = Rk86_clock
module Private = Rk86_engine.Private

(* the build of the engine: the constant ROMs of the circuit, or the loadable-ROM build (not shipped),
   which is given the ROMs of Rk86.Roms, or no font *)
type roms = Constant | Loadable of { zero_font : bool }

let roms = ref Constant

(* the console tier passing over the quiet clocks *)
let skip = ref false

let lib =
  lazy
    (Private.with_captured_output ~log:(Private.log "callscript") (fun () ->
         match !roms with
         | Constant -> Abi.load ~cache:true ~test:true
         | Loadable _ -> Abi.load_loadable ~cache:true ~test:true))

let run_clocks = ref 0
let run_seconds = ref 0.

module Native = struct
  type engine = unit ptr

  let lib () = Lazy.force lib
  let roles () = (lib ()).roles ()

  (* a C array of at least one element, so that an empty list still has an address *)
  let array typ l =
    let a = CArray.make typ (max 1 (List.length l)) in
    List.iteri (CArray.set a) l;
    a

  let bytes s =
    let a = CArray.make char (String.length s) in
    String.iteri (CArray.set a) s;
    a

  let tier_code : Rk86_observe.Samples.tier -> int = function Full -> 0 | Console -> 1

  let create ~tier ~keep ~watch ~image =
    let lib = lib () in
    let kept = array int keep
    and watched = array uint16_t (List.map Unsigned.UInt16.of_int watch)
    and image = bytes image
    and monitor = bytes Rk86.Roms.monitor
    and font = bytes Rk86.Roms.font in
    let none = from_voidp char null in
    let monitor, font =
      match !roms with
      | Constant -> (none, none)
      | Loadable { zero_font } ->
          (CArray.start monitor, if zero_font then none else CArray.start font)
    in
    let h =
      lib.create (tier_code tier) (CArray.start kept) (List.length keep) (CArray.start watched)
        (List.length watch) (CArray.start image) monitor font
    in
    if is_null h then failwith "the engine refused the ROMs";
    lib.set_skip h (Bool.to_int !skip);
    h

  let set_tier h ~tier ~keep =
    (lib ()).set_tier h (tier_code tier) (CArray.start (array int keep)) (List.length keep)

  let stage h ~image ~sha256 = (lib ()).stage h (CArray.start (bytes image)) sha256
  let action h ~cycle ~kind ~a ~b = (lib ()).action h (Clock.to_int64 cycle) kind a b
  let cycle h = Clock.of_int64 ((lib ()).cycle h)

  let run h ~clocks ~stop =
    let lib = lib () in
    let from = cycle h and start = Unix.gettimeofday () in
    let length = Int64.to_int (lib.run h (Int64.of_int clocks) stop) in
    run_seconds := !run_seconds +. (Unix.gettimeofday () -. start);
    run_clocks := !run_clocks + Clock.diff (cycle h) from;
    string_from_ptr (lib.batch h) ~length

  let hits h = (lib ()).stop_hits h
  let break h ~addr ~on = (lib ()).break h addr (Bool.to_int on)
  let ram h address = (lib ()).ram h address
  let rom h address = (lib ()).rom h address
  let shadowed h = (lib ()).shadowed h
  let seed h ~cycle = ignore (Option.get (lib ()).set_cycle h (Clock.to_int64 cycle))
  let close h = (lib ()).close h
end

module Runner = Callscript.Make (Native)

let write file text = Out_channel.with_open_bin file (fun oc -> output_string oc text)
let read file = In_channel.with_open_bin file In_channel.input_all

let record (recipe : Recipes.t) dir =
  let images = Hashtbl.create 4 in
  let t = Runner.create ~images:(Hashtbl.find images) in
  let image bytes =
    let name = Printf.sprintf "%s-%d.bin" recipe.name (Hashtbl.length images) in
    write (Filename.concat dir name) bytes;
    Hashtbl.replace images name bytes;
    name
  in
  let exec_bytes op =
    let r = Runner.step t op in
    print_endline r.line;
    r.bytes
  in
  let exec op = ignore (exec_bytes op) in
  recipe.run { Recipes.exec; exec_bytes; cycle = (fun () -> Runner.cycle t); image };
  let script = Runner.script t in
  let used =
    match Callscript.parse script with
    | Ok ops ->
        List.sort_uniq compare
          (List.filter_map
             (function
               | Callscript.Ram _ -> Some "ram"
               | Rom _ -> Some "rom"
               | Shadowed -> Some "shadow"
               | _ -> None)
             ops)
    | Error m -> failwith m
  in
  if used <> List.sort compare recipe.uses then
    failwith (Printf.sprintf "%s: it reads %s" recipe.name (String.concat "," used));
  write (Filename.concat dir (recipe.name ^ ".calls")) script

(* [dump]: the line whose bytes to write, and the directory *)
let replay ~dump script =
  let ops =
    match Callscript.parse (read script) with
    | Ok ops -> ops
    | Error m -> failwith (script ^ ": " ^ m)
  in
  let t = Runner.create ~images:(fun f -> read (Filename.concat (Filename.dirname script) f)) in
  List.iteri
    (fun i op ->
      let r = Runner.step t op in
      print_endline r.line;
      match dump with
      | Some (line, dir) when line = i + 1 ->
          write (Filename.concat dir (Printf.sprintf "native-%d.bin" line)) r.bytes
      | _ -> ())
    ops

let usage () =
  prerr_endline
    "usage: rk86_callscript recipes [--cyclesim]\n\
    \       rk86_callscript record <recipe> <directory>\n\
    \       rk86_callscript replay [--time] [--skip] [--roms loadable|zero-font] [--dump <line> \
     <directory>] <script>";
  exit 2

let () =
  match Array.to_list Sys.argv |> List.tl with
  | [ "recipes" ] -> List.iter (fun (r : Recipes.t) -> print_endline r.name) Recipes.all
  | [ "recipes"; "--cyclesim" ] ->
      List.iter (fun (r : Recipes.t) -> if r.cyclesim then print_endline r.name) Recipes.all
  | [ "record"; name; dir ] -> (
      match List.find_opt (fun (r : Recipes.t) -> r.name = name) Recipes.all with
      | Some r -> record r dir
      | None -> usage ())
  | "replay" :: args ->
      let rec options ~time ~dump = function
        | "--time" :: rest -> options ~time:true ~dump rest
        | "--skip" :: rest ->
            skip := true;
            options ~time ~dump rest
        | "--roms" :: kind :: rest ->
            (roms :=
               match kind with
               | "loadable" -> Loadable { zero_font = false }
               | "zero-font" -> Loadable { zero_font = true }
               | _ -> usage ());
            options ~time ~dump rest
        | "--dump" :: line :: dir :: rest ->
            options ~time ~dump:(Some (int_of_string line, dir)) rest
        | [ script ] ->
            replay ~dump script;
            if time then
              Printf.eprintf "native: %d clocks in %.2f s, %.0f clocks/s\n" !run_clocks !run_seconds
                (float_of_int !run_clocks /. !run_seconds)
        | _ -> usage ()
      in
      options ~time:false ~dump:None args
  | _ -> usage ()
