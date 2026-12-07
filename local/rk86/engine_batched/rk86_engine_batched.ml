open Ctypes
module Private = Rk86_engine.Private
module Samples = Rk86_observe.Samples
module Producer = Rk86_engine.Producer
module Stop = Rk86_engine.Stop

type options = { cache : bool }

let default = { cache = true }

(* the commands that build the library, from its directory: the model, then the stub with it. A
   profiled build of the stub's own main runs the boot, and the library is built again from the
   profile. *)
let build_commands ~ram_member =
  let objects =
    "obj/verilated.o obj/verilated_threads.o obj/rk86_samples_stub.o obj/Vrk86_top__ALL.a"
  in
  let make cflags =
    Printf.sprintf
      "make -C obj -f Vrk86_top.mk OPT_FAST=-O3 VM_USER_CFLAGS='-fPIC -O3 -DRK86_RAM=%s %s' \
       Vrk86_top__ALL.a verilated.o verilated_threads.o rk86_samples_stub.o"
      ram_member cflags
  in
  [
    "verilator --cc --top-module rk86_top -O3 -Wno-fatal -Wno-COMBDLY -Wno-CMPCONST -Wno-UNSIGNED \
     --Mdir obj rk86_top.v rk86_samples_stub.cpp";
    make "-DRK86_TRAIN -fprofile-generate -fprofile-update=single";
    "g++ -fprofile-generate -o train " ^ objects ^ " -lpthread";
    "./train";
    "rm -f obj/*.o obj/*.a";
    make "-fprofile-use -fprofile-correction -Wno-missing-profile -Wno-coverage-mismatch";
    "g++ -O3 -shared -o rk86_batched.so " ^ objects ^ " -lpthread";
  ]

let rec mkdir_p dir =
  if not (Sys.file_exists dir) then begin
    mkdir_p (Filename.dirname dir);
    Sys.mkdir dir 0o700
  end

let remove_tree dir = ignore (Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote dir)))

(* the simulation build with an idle bench, the RAM readable from C++ *)
let verilog () =
  let circuit = Rk86.Top.circuit_loaded () in
  Hardcaml.Signal_graph.filter (Hardcaml.Circuit.signal_graph circuit) ~f:(fun s ->
      (not (Hardcaml.Signal.is_empty s)) && List.mem Rk86.Ram.name (Hardcaml.Signal.names s))
  |> List.iter (fun s -> ignore (Hardcaml.Signal.set_comment s "verilator public_flat_rd"));
  let b = Buffer.create (1 lsl 20) in
  Hardcaml.Rtl.output ~output_mode:(To_buffer b) Verilog circuit;
  Buffer.contents b

let write file text = Out_channel.with_open_bin file (fun oc -> output_string oc text)

let build ~cache =
  let root = Filename.concat (Sys.getenv "TMPDIR") "batched" in
  let builds = Filename.concat root "build" and cache_dir = Filename.concat root "cache" in
  mkdir_p builds;
  mkdir_p cache_dir;
  let ram_member = Rk86.Ram.name in
  let commands = build_commands ~ram_member in
  let verilog = verilog () in
  let key =
    Digest.to_hex (Digest.string (String.concat "\000" (verilog :: Stub_source.text :: commands)))
  in
  let library = Filename.concat cache_dir (key ^ ".so") in
  if not (cache && Sys.file_exists library) then begin
    let dir = Filename.temp_dir ~temp_dir:builds "b" "" in
    write (Filename.concat dir "rk86_top.v") verilog;
    write (Filename.concat dir "rk86_samples_stub.cpp") Stub_source.text;
    List.iter
      (fun command ->
        let full = Printf.sprintf "cd %s && %s" (Filename.quote dir) command in
        if Sys.command full <> 0 then failwith ("command failed: " ^ command))
      commands;
    Sys.rename (Filename.concat dir "rk86_batched.so") library;
    remove_tree dir
  end;
  library

type lib = {
  roles : unit -> string;
  create : int -> int ptr -> int -> Unsigned.uint16 ptr -> int -> char ptr -> unit ptr;
  stage : unit ptr -> char ptr -> string -> int;
  action : unit ptr -> int64 -> int -> int64 -> int64 -> int;
  run : unit ptr -> int64 -> int -> int64;
  batch : unit ptr -> char ptr;
  cycle : unit ptr -> int64;
  ram : unit ptr -> int -> int;
  close : unit ptr -> unit;
}

let bind path =
  let from = Dl.dlopen ~filename:path ~flags:[ Dl.RTLD_NOW ] in
  let f name typ = Foreign.foreign ~from name typ in
  {
    roles = f "rk86_roles" (void @-> returning string);
    create =
      f "rk86_create"
        (int @-> ptr int @-> int @-> ptr uint16_t @-> int @-> ptr char @-> returning (ptr void));
    stage = f "rk86_stage" (ptr void @-> ptr char @-> string @-> returning int);
    action = f "rk86_action" (ptr void @-> int64_t @-> int @-> int64_t @-> int64_t @-> returning int);
    run = f "rk86_run" (ptr void @-> int64_t @-> int @-> returning int64_t);
    batch = f "rk86_batch" (ptr void @-> returning (ptr char));
    cycle = f "rk86_cycle" (ptr void @-> returning int64_t);
    ram = f "rk86_ram" (ptr void @-> int @-> returning int);
    close = f "rk86_close" (ptr void @-> returning void);
  }

(* a C array of at least one element, so that an empty list still has an address *)
let array typ l =
  let a = CArray.make typ (max 1 (List.length l)) in
  List.iteri (CArray.set a) l;
  a

let roles_text tier =
  String.concat ","
    (List.map (fun (name, width) -> Printf.sprintf "%s:%d" name width) (Samples.roles tier))

module Make (O : sig
  val options : options
end) =
struct
  type t = {
    lib : lib;
    h : unit ptr;
    header : Samples.header;
    header_bytes : string;
    images : sha256:string -> string;
    mutable schedule : Rk86_engine.Session.Schedule.t;
    mutable cycle : int;
    mutable closed : bool;
  }

  let create ~tier ?(watch = Rk86_observe.Observe.Watch.monitor)
      ?(images = Rk86_engine.Engine.no_images) ~image () =
    let header = Samples.header ~tier ~watch in
    let lib =
      Private.with_captured_output ~log:(Private.log "engine-batched") (fun () ->
          let lib = bind (build ~cache:O.options.cache) in
          if lib.roles () <> roles_text Samples.Full then
            failwith "the stub's roles differ from the sample stream's";
          lib)
    in
    let full = List.map fst (Samples.roles Samples.Full) in
    let keep =
      List.map (fun (name, _) -> Option.get (List.find_index (String.equal name) full)) header.roles
    in
    let image = Rk86.Sim.image image in
    let bytes = CArray.make char (String.length image) in
    String.iteri (CArray.set bytes) image;
    let keep = array int keep and watch = array uint16_t (List.map Unsigned.UInt16.of_int watch) in
    let h =
      lib.create
        (match tier with Samples.Full -> 0 | Console -> 1)
        (CArray.start keep) (List.length header.roles) (CArray.start watch)
        (List.length header.watch) (CArray.start bytes)
    in
    let t =
      {
        lib;
        h;
        header;
        header_bytes = Producer.header_bytes (Producer.create header);
        images;
        schedule = Rk86_engine.Session.Schedule.initial;
        cycle = 0;
        closed = false;
      }
    in
    String.iteri
      (fun a c ->
        if lib.ram h a <> Char.code c then failwith "the RAM of the model is not the image")
      image;
    t

  let header t = t.header
  let header_bytes t = t.header_bytes

  let queue t kind a b =
    if t.lib.action t.h (Int64.of_int t.cycle) kind a b <> 0 then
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
    let mask =
      (if Stop.mem stop Watched_fetch then 1 else 0) lor if Stop.mem stop Ppi_read then 2 else 0
    in
    let length = Int64.to_int (t.lib.run t.h (Int64.of_int clocks) mask) in
    t.cycle <- Int64.to_int (t.lib.cycle t.h);
    string_from_ptr (t.lib.batch t.h) ~length

  let cycle t = t.cycle

  let ram t =
    Some
      (fun address ->
        match t.lib.ram t.h address with -1 -> invalid_arg "Rk86_engine.ram" | v -> v)

  let close t =
    if not t.closed then begin
      t.closed <- true;
      t.lib.close t.h
    end
end

include Make (struct
  let options = default
end)
