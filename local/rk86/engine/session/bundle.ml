type t = { session : Session.t; images : (string, string) Hashtbl.t }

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

let ( let* ) = Result.bind
let log_name = "session.log"
let image_name d = "images/" ^ d ^ ".bin"

let load find =
  let* text = find log_name in
  let* text = Option.to_result ~none:(log_name ^ " is missing") text in
  let* session = Session.parse text in
  let rec images acc = function
    | [] -> make session ~images:acc
    | d :: rest -> (
        let* image = find (image_name d) in
        match image with
        | None -> Error ("image " ^ d ^ " is missing")
        | Some image when Session.digest image <> d ->
            Error (Printf.sprintf "image %s is corrupt: its digest is %s" d (Session.digest image))
        | Some image -> images (image :: acc) rest)
  in
  images [] (Session.digests session)

let entries t =
  (log_name, Session.print t.session)
  :: List.map (fun d -> (image_name d, resolve t ~sha256:d)) (Session.digests t.session)
