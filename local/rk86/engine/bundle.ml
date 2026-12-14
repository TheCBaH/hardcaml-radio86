include Rk86_session.Bundle

let ( let* ) = Result.bind
let directory ~private_tree ~name = Filename.concat (Filename.concat private_tree "sessions") name

let read file =
  try Ok (In_channel.with_open_bin file In_channel.input_all) with Sys_error m -> Error m

let open_ path =
  if Sys.file_exists path && not (Sys.is_directory path) then
    let* archive = read path in
    let* files = Rk86_web_core.Tar.read archive in
    load (fun name -> Ok (List.assoc_opt name files))
  else
    load (fun name ->
        let file = Filename.concat path name in
        if Sys.file_exists file then Result.map Option.some (read file) else Ok None)

let of_files ~session ~images =
  let* text = read session in
  let* session = Session.parse text in
  let rec go acc = function
    | [] -> make session ~images:(List.rev acc)
    | f :: rest ->
        let* image = read f in
        go (image :: acc) rest
  in
  go [] images

let rec mkdir_p dir =
  if not (Sys.file_exists dir) then begin
    mkdir_p (Filename.dirname dir);
    Sys.mkdir dir 0o700
  end

let save ~dir session ~images =
  let* t = make session ~images in
  if Sys.file_exists dir then Error (dir ^ " exists")
  else
    try
      mkdir_p dir;
      let sub = Filename.concat dir "images" in
      Sys.mkdir sub 0o700;
      List.iter
        (fun d ->
          Out_channel.with_open_bin
            (Filename.concat sub (d ^ ".bin"))
            (fun oc -> output_string oc (resolve t ~sha256:d)))
        (Session.digests session);
      Out_channel.with_open_bin (Filename.concat dir "session.log") (fun oc ->
          output_string oc (Session.print session));
      Ok ()
    with Sys_error m -> Error m
