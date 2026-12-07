type t = { session : Session.t; images : (string, string) Hashtbl.t }

let ( let* ) = Result.bind
let directory ~private_tree ~name = Filename.concat (Filename.concat private_tree "sessions") name
let session t = t.session

let resolve t ~sha256 =
  match Hashtbl.find_opt t.images sha256 with
  | Some image -> image
  | None -> invalid_arg ("Bundle.resolve: no image " ^ sha256)

let make session ~images =
  let table = Hashtbl.create 8 in
  List.iter (fun image -> Hashtbl.replace table (Session.digest image) image) images;
  match List.find_opt (fun d -> not (Hashtbl.mem table d)) (Session.digests session) with
  | Some d -> Error ("image " ^ d ^ " is missing")
  | None -> Ok { session; images = table }

let read file =
  try Ok (In_channel.with_open_bin file In_channel.input_all) with Sys_error m -> Error m

let open_ dir =
  let* text = read (Filename.concat dir "session.log") in
  let* session = Session.parse text in
  let table = Hashtbl.create 8 in
  let rec images = function
    | [] -> Ok { session; images = table }
    | d :: rest ->
        let file = Filename.concat (Filename.concat dir "images") (d ^ ".bin") in
        if not (Sys.file_exists file) then Error ("image " ^ d ^ " is missing")
        else
          let* image = read file in
          if Session.digest image <> d then
            Error (Printf.sprintf "image %s is corrupt: its digest is %s" d (Session.digest image))
          else begin
            Hashtbl.replace table d image;
            images rest
          end
  in
  images (Session.digests session)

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
      Hashtbl.iter
        (fun d image ->
          if List.mem d (Session.digests session) then
            Out_channel.with_open_bin
              (Filename.concat sub (d ^ ".bin"))
              (fun oc -> output_string oc image))
        t.images;
      Out_channel.with_open_bin (Filename.concat dir "session.log") (fun oc ->
          output_string oc (Session.print session));
      Ok ()
    with Sys_error m -> Error m
