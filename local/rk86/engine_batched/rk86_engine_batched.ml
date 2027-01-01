open Ctypes
module Private = Rk86_engine.Private
module Samples = Rk86_observe.Samples
module Clock = Rk86_clock
module Producer = Rk86_engine.Producer
module Stop = Rk86_engine.Stop

type options = { cache : bool; test : bool; skip : bool }

let default = { cache = true; test = false; skip = false }

(* the commands that build the library, from the directory of the verilated model. A profiled build
   of the stub's own main runs the boot, and the library is built again from the profile. A loadable
   build, which is not shipped, is built once, without a profile. *)
let build_commands ~ram_member ~test ~(roms : Rk86.Top.roms) =
  let objects =
    "obj/verilated.o obj/verilated_threads.o obj/rk86_samples_stub.o obj/Vrk86_top__ALL.a"
  in
  let make cflags =
    let cflags = if test then "-DRK86_TEST " ^ cflags else cflags in
    let monitor, font = Rk86_model.rom_members in
    let cflags =
      match roms with
      | Constant -> cflags
      | Loadable ->
          Printf.sprintf "-DRK86_LOADABLE -DRK86_MONITOR=%s -DRK86_FONT=%s %s" monitor font cflags
    in
    Printf.sprintf
      "make -C obj -f Vrk86_top.mk OPT_FAST=-O3 VM_USER_CFLAGS='-fPIC -O3 -DRK86_RAM=%s %s' \
       Vrk86_top__ALL.a verilated.o verilated_threads.o rk86_samples_stub.o"
      ram_member cflags
  in
  let link = "g++ -O3 -shared -o rk86_batched.so " ^ objects ^ " -lpthread" in
  match roms with
  | Loadable -> [ make ""; link ]
  | Constant ->
      [
        make "-DRK86_TRAIN -fprofile-generate -fprofile-update=single";
        "g++ -fprofile-generate -o train " ^ objects ^ " -lpthread";
        "./train";
        "rm -f obj/*.o obj/*.a";
        make "-fprofile-use -fprofile-correction -Wno-missing-profile -Wno-coverage-mismatch";
        link;
      ]

let rec mkdir_p dir =
  if not (Sys.file_exists dir) then begin
    mkdir_p (Filename.dirname dir);
    Sys.mkdir dir 0o700
  end

let remove_tree dir = ignore (Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote dir)))

let build ~cache ~test ~roms =
  let root = Filename.concat (Sys.getenv "TMPDIR") "batched" in
  let builds = Filename.concat root "build" and cache_dir = Filename.concat root "cache" in
  mkdir_p builds;
  mkdir_p cache_dir;
  let commands = build_commands ~ram_member:Rk86_model.ram_member ~test ~roms in
  let verilog = Rk86_model.verilog ~roms () in
  let key =
    let inputs =
      verilog :: Rk86_model.stub :: Rk86_model.rom_header ~roms () :: Rk86_model.command :: commands
    in
    Digest.to_hex (Digest.string (String.concat "\000" inputs))
  in
  let library = Filename.concat cache_dir (key ^ ".so") in
  if not (cache && Sys.file_exists library) then begin
    let dir = Filename.temp_dir ~temp_dir:builds "b" "" in
    Rk86_model.generate ~roms ~dir ~verilog ();
    List.iter
      (fun command ->
        let full = Printf.sprintf "cd %s && %s" (Filename.quote dir) command in
        if Sys.command full <> 0 then failwith ("command failed: " ^ command))
      commands;
    Sys.rename (Filename.concat dir "rk86_batched.so") library;
    remove_tree dir
  end;
  library

module Abi = struct
  type t = {
    roles : unit -> string;
    create :
      int ->
      int ptr ->
      int ->
      Unsigned.uint16 ptr ->
      int ->
      char ptr ->
      char ptr ->
      char ptr ->
      unit ptr;
    set_tier : unit ptr -> int -> int ptr -> int -> int;
    set_skip : unit ptr -> int -> unit;
    stage : unit ptr -> char ptr -> string -> int;
    action : unit ptr -> int64 -> int -> int64 -> int64 -> int;
    run : unit ptr -> int64 -> int -> int64;
    stop_hits : unit ptr -> int;
    break : unit ptr -> int -> int -> int;
    batch : unit ptr -> char ptr;
    cycle : unit ptr -> int64;
    ram : unit ptr -> int -> int;
    rom : unit ptr -> int -> int;
    shadowed : unit ptr -> int;
    close : unit ptr -> unit;
    set_cycle : (unit ptr -> int64 -> int) option;  (** of a test build *)
  }

  let bind ~test path =
    let from = Dl.dlopen ~filename:path ~flags:[ Dl.RTLD_NOW ] in
    let f name typ = Foreign.foreign ~from name typ in
    {
      roles = f "rk86_roles" (void @-> returning string);
      create =
        f "rk86_create"
          (int @-> ptr int @-> int @-> ptr uint16_t @-> int @-> ptr char @-> ptr char @-> ptr char
          @-> returning (ptr void));
      set_tier = f "rk86_set_tier" (ptr void @-> int @-> ptr int @-> int @-> returning int);
      set_skip = f "rk86_set_skip" (ptr void @-> int @-> returning void);
      stage = f "rk86_stage" (ptr void @-> ptr char @-> string @-> returning int);
      action =
        f "rk86_action" (ptr void @-> int64_t @-> int @-> int64_t @-> int64_t @-> returning int);
      run = f "rk86_run" (ptr void @-> int64_t @-> int @-> returning int64_t);
      stop_hits = f "rk86_stop_hits" (ptr void @-> returning int);
      break = f "rk86_break" (ptr void @-> int @-> int @-> returning int);
      batch = f "rk86_batch" (ptr void @-> returning (ptr char));
      cycle = f "rk86_cycle" (ptr void @-> returning int64_t);
      ram = f "rk86_ram" (ptr void @-> int @-> returning int);
      rom = f "rk86_rom" (ptr void @-> int @-> returning int);
      shadowed = f "rk86_shadowed" (ptr void @-> returning int);
      close = f "rk86_close" (ptr void @-> returning void);
      set_cycle =
        (if test then Some (f "rk86_test_set_cycle" (ptr void @-> int64_t @-> returning int))
         else None);
    }

  let load ~cache ~test = bind ~test (build ~cache ~test ~roms:Constant)
  let load_loadable ~cache ~test = bind ~test (build ~cache ~test ~roms:Loadable)
end

(* a C array of at least one element, so that an empty list still has an address *)
let array typ l =
  let a = CArray.make typ (max 1 (List.length l)) in
  List.iteri (CArray.set a) l;
  a

let roles_text tier =
  String.concat ","
    (List.map (fun (name, width) -> Printf.sprintf "%s:%d" name width) (Samples.roles tier))

let tier_code : Samples.tier -> int = function Full -> 0 | Console -> 1

(* the Full index of each role the tier sends *)
let keep (header : Samples.header) =
  let full = List.map fst (Samples.roles Samples.Full) in
  List.map (fun (name, _) -> Option.get (List.find_index (String.equal name) full)) header.roles

module Make (O : sig
  val options : options
end) =
struct
  type t = {
    lib : Abi.t;
    h : unit ptr;
    mutable header : Samples.header;
    mutable header_bytes : string;
    images : sha256:string -> string;
    mutable schedule : Rk86_engine.Session.Schedule.t;
    mutable cycle : Clock.t;
    mutable closed : bool;
  }

  let create ~tier ?(watch = Rk86_observe.Observe.Watch.monitor)
      ?(images = Rk86_engine.Engine.no_images) ~image () =
    let header = Samples.header ~tier ~watch in
    let lib =
      Private.with_captured_output ~log:(Private.log "engine-batched") (fun () ->
          let lib = Abi.load ~cache:O.options.cache ~test:O.options.test in
          if lib.roles () <> roles_text Samples.Full then
            failwith "the stub's roles differ from the sample stream's";
          lib)
    in
    let image = Rk86.Sim.image image in
    let bytes = CArray.make char (String.length image) in
    String.iteri (CArray.set bytes) image;
    let keep = array int (keep header)
    and watch = array uint16_t (List.map Unsigned.UInt16.of_int watch) in
    let h =
      lib.create (tier_code tier) (CArray.start keep) (List.length header.roles)
        (CArray.start watch) (List.length header.watch) (CArray.start bytes) (from_voidp char null)
        (from_voidp char null)
    in
    let t =
      {
        lib;
        h;
        header;
        header_bytes = Producer.header_bytes (Producer.create header);
        images;
        schedule = Rk86_engine.Session.Schedule.initial;
        cycle = Clock.zero;
        closed = false;
      }
    in
    lib.set_skip h (Bool.to_int O.options.skip);
    String.iteri
      (fun a c ->
        if lib.ram h a <> Char.code c then failwith "the RAM of the model is not the image")
      image;
    t

  let header t = t.header
  let header_bytes t = t.header_bytes

  let set_tier t tier =
    if tier <> t.header.tier then begin
      let header = Samples.header ~tier ~watch:t.header.watch in
      let roles = array int (keep header) in
      if t.lib.set_tier t.h (tier_code tier) (CArray.start roles) (List.length header.roles) <> 0
      then invalid_arg "Rk86_engine_batched.set_tier";
      t.header <- header;
      t.header_bytes <- Producer.header_bytes (Producer.create header)
    end

  let queue t kind a b =
    if t.lib.action t.h (Clock.to_int64 t.cycle) kind a b <> 0 then
      invalid_arg "Rk86_engine_batched.apply"

  let apply t (action : Rk86_engine.Session.action) =
    match action with
    | Stop | Checkpoint _ -> ()
    | Keys { keys; modifiers } ->
        t.schedule <- Rk86_engine.Engine.admit t.schedule ~at:t.cycle action;
        queue t 0 keys (Int64.of_int modifiers)
    | Reset ->
        t.schedule <- Rk86_engine.Engine.admit t.schedule ~at:t.cycle action;
        queue t 1 0L 0L
    | Load { sha256; _ } ->
        let image = Rk86_engine.Engine.load_image ~images:t.images ~sha256 in
        t.schedule <- Rk86_engine.Engine.admit t.schedule ~at:t.cycle action;
        let bytes = CArray.make char (String.length image) in
        String.iteri (CArray.set bytes) image;
        queue t 2 (Int64.of_int (t.lib.stage t.h (CArray.start bytes) sha256)) 0L

  let run t ~clocks ?(stop = Stop.none) () =
    if clocks < 1 then invalid_arg "Rk86_engine.run: clocks must be at least 1";
    let length = Int64.to_int (t.lib.run t.h (Int64.of_int clocks) (Stop.to_int stop)) in
    t.cycle <- Clock.of_int64 (t.lib.cycle t.h);
    string_from_ptr (t.lib.batch t.h) ~length

  let hits t = Stop.of_int (t.lib.stop_hits t.h)

  let set_break t addr on =
    if t.lib.break t.h addr (Bool.to_int on) <> 0 then invalid_arg "Rk86_engine.set_break"

  let cycle t = t.cycle

  let seed t cycle =
    match t.lib.set_cycle with
    | Some set when set t.h (Clock.to_int64 cycle) = 0 -> t.cycle <- cycle
    | _ -> invalid_arg "Rk86_engine_batched.seed"

  let ram t =
    Some
      (fun address ->
        match t.lib.ram t.h address with -1 -> invalid_arg "Rk86_engine.ram" | v -> v)

  let rom t =
    Some
      (fun address ->
        match t.lib.rom t.h address with -1 -> invalid_arg "Rk86_engine.rom" | v -> v)

  let shadowed t = Some (t.lib.shadowed t.h <> 0)

  let close t =
    if not t.closed then begin
      t.closed <- true;
      t.lib.close t.h
    end
end

include Make (struct
  let options = default
end)
