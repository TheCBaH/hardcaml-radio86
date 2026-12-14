(* A backend whose compiler fails: nothing of its output reaches the streams of the process, it is in the
   private log, and its files are under the private directory. The backend runs in a child of its own,
   whose streams are files. *)
module Private = Rk86_engine.Private

let marker = "rk86-failing-compiler-marker"

(* the compiler of [backend]: a program that prints the marker on both streams and fails *)
let compiler_script work =
  let file = Filename.concat work "compiler.sh" in
  Out_channel.with_open_bin file (fun oc ->
      Printf.fprintf oc "#!/bin/sh\necho %s\necho %s >&2\nexit 1\n" marker marker);
  Unix.chmod file 0o700;
  file

let build backend work =
  let engine : (module Rk86_engine.Engine.S) =
    match backend with
    | "c" ->
        (module Rk86_engine_c.Make (struct
          let compiler_command = compiler_script work
        end))
    | "batched" ->
        (module Rk86_engine_batched.Make (struct
          let options = { Rk86_engine_batched.default with cache = false }
        end))
    | "verilator" ->
        (module Rk86_engine_verilator.Make (struct
          let options = { Rk86_engine_verilator.default with cache = false }
        end))
    | b -> failwith ("no backend " ^ b)
  in
  let module E = (val engine) in
  try
    ignore (E.create ~tier:Console ~image:"" ());
    print_endline "engine built"
  with Private.Failed log ->
    print_endline (Private.failure_line log);
    exit 1

let read file = In_channel.with_open_bin file In_channel.input_all

let contains text part =
  let n = String.length part in
  let rec go i = i + n <= String.length text && (String.sub text i n = part || go (i + 1)) in
  go 0

let listing dir = try Array.to_list (Sys.readdir dir) with Sys_error _ -> []

(* what a build of the backends would leave in the system's temporary directory *)
let strays () =
  List.filter
    (fun f ->
      List.exists (fun p -> String.starts_with ~prefix:p f) [ "hardcaml_c"; "rk86_top"; "circuit" ])
    (listing "/tmp")

let spawn ~backend ~work ~tmp ~out ~err =
  let shim = Filename.concat work "bin" in
  Sys.mkdir shim 0o700;
  let verilator = Filename.concat shim "verilator" in
  Out_channel.with_open_bin verilator (fun oc ->
      Printf.fprintf oc "#!/bin/sh\necho %s\necho %s >&2\nexit 1\n" marker marker);
  Unix.chmod verilator 0o700;
  let env =
    Array.append
      [|
        "TMPDIR=" ^ tmp;
        ("PATH=" ^ shim ^ ":" ^ try Sys.getenv "PATH" with Not_found -> "/usr/bin:/bin");
      |]
      (Array.of_list
         (List.filter
            (fun s ->
              not (String.starts_with ~prefix:"TMPDIR=" s || String.starts_with ~prefix:"PATH=" s))
            (Array.to_list (Unix.environment ()))))
  in
  let open_file f = Unix.openfile f [ O_WRONLY; O_CREAT; O_TRUNC ] 0o600 in
  let fout = open_file out and ferr = open_file err in
  let pid =
    Unix.create_process_env Sys.executable_name
      [| Sys.executable_name; "--failing"; backend; work |]
      env Unix.stdin fout ferr
  in
  Unix.close fout;
  Unix.close ferr;
  snd (Unix.waitpid [] pid)

let run ~private_tree ~rom_scan ~upload =
  let dir = Filename.concat private_tree "failure" in
  List.iter
    (fun backend ->
      let work = Filename.concat dir backend in
      ignore (Sys.command (Printf.sprintf "rm -rf %s && mkdir -p %s/tmp" work work));
      let out = Filename.concat work "stdout" and err = Filename.concat work "stderr" in
      let before = strays () in
      let status = spawn ~backend ~work ~tmp:(Filename.concat work "tmp") ~out ~err in
      let log = Filename.concat (Filename.concat work "tmp") ("engine-" ^ backend ^ ".log") in
      let check what ok =
        if not ok then failwith (Printf.sprintf "failure path (%s): %s" backend what)
      in
      check "the backend failed" (status = Unix.WEXITED 1);
      check "the marker is in the log" (Sys.file_exists log && contains (read log) marker);
      check "no marker on stdout" (not (contains (read out) marker));
      check "no marker on stderr" (not (contains (read err) marker));
      check "the failure line" (contains (read out) (Private.failure_line log));
      check "nothing in the system's temporary directory" (strays () = before);
      check "files under the private directory"
        (match backend with
        | "c" ->
            List.exists
              (String.starts_with ~prefix:"hardcaml_c")
              (listing (Filename.concat work "tmp"))
        | "batched" -> listing (Filename.concat work "tmp/batched/build") <> []
        | _ -> listing (Filename.concat work "tmp/verilator/build") <> []);
      let scanned = List.filter Sys.file_exists [ out; err; upload ] in
      check "rom-scan" (Sys.command (String.concat " " (rom_scan :: scanned) ^ " > /dev/null") = 0);
      Printf.printf "failure path %s: ok\n%!" backend)
    [ "c"; "verilator"; "batched" ]
