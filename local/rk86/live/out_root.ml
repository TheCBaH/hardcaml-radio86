(* The output root: --out, then $RK86_OUT, then <repo>/out, made absolute. *)

let rec repo_root dir =
  if Sys.file_exists (Filename.concat dir "dune-project") then Some dir
  else
    let up = Filename.dirname dir in
    if up = dir then None else repo_root up

let absolute dir = if Filename.is_relative dir then Filename.concat (Sys.getcwd ()) dir else dir

let resolve ?out () =
  match out with
  | Some dir -> absolute dir
  | None -> (
      match Sys.getenv_opt "RK86_OUT" with
      | Some dir when dir <> "" -> absolute dir
      | _ -> (
          match repo_root (Sys.getcwd ()) with
          | Some root -> Filename.concat root "out"
          | None -> failwith "Out_root.resolve: no dune-project above the current directory"))

let rec mkdir_p dir =
  if not (Sys.file_exists dir) then begin
    mkdir_p (Filename.dirname dir);
    Sys.mkdir dir 0o755
  end

let private_tree ?out () = Filename.concat (Filename.concat (resolve ?out ()) "rk86") "private"

let private_directory ?out name =
  let dir = Filename.concat (private_tree ?out ()) name in
  mkdir_p dir;
  dir
