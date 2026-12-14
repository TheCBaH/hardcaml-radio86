type t = { session : Session.t; images : (string, string) Hashtbl.t }

let ( let* ) = Result.bind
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
