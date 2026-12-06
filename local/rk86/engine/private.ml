let tmpdir_refusal =
  "native engines need TMPDIR under <out>/rk86/private/tmp: start rk86_console through \
   local/scripts/rk86-console.sh"

let has_dot_dot path = List.mem ".." (String.split_on_char '/' path)

let check_tmpdir ~private_tree =
  let tmp = Filename.concat private_tree "tmp" in
  let under dir =
    dir = tmp
    || String.length dir > String.length tmp
       && String.sub dir 0 (String.length tmp + 1) = tmp ^ "/"
  in
  match Sys.getenv_opt "TMPDIR" with
  | Some dir
    when (not (Filename.is_relative dir))
         && (not (has_dot_dot dir))
         && under dir && Sys.file_exists dir && Sys.is_directory dir ->
      Ok dir
  | _ -> Error tmpdir_refusal

exception Failed of string

let failure_line log = Printf.sprintf "engine failed; see %s" log

let append log text =
  Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_append ] 0o600 log (fun oc ->
      output_string oc text)

let diagnose ~log exn =
  append log (Printf.sprintf "%s\n%s\n" (Printexc.to_string exn) (Printexc.get_backtrace ()))

let with_captured_output ~log f =
  flush stdout;
  flush stderr;
  let out = Unix.dup ~cloexec:true Unix.stdout and err = Unix.dup ~cloexec:true Unix.stderr in
  let fd = Unix.openfile log [ O_WRONLY; O_CREAT; O_APPEND; O_CLOEXEC ] 0o600 in
  Unix.dup2 fd Unix.stdout;
  Unix.dup2 fd Unix.stderr;
  Unix.close fd;
  let restore () =
    flush stdout;
    flush stderr;
    Unix.dup2 out Unix.stdout;
    Unix.dup2 err Unix.stderr;
    Unix.close out;
    Unix.close err
  in
  match f () with
  | v ->
      restore ();
      v
  | exception exn ->
      diagnose ~log exn;
      restore ();
      raise (Failed log)

let log name =
  match Sys.getenv_opt "TMPDIR" with
  | Some dir -> Filename.concat dir (name ^ ".log")
  | None -> failwith "Private.log: TMPDIR is not set"
