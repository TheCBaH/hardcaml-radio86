(* The analyzer over a run of the machine as it goes. *)
module Sim = Rk86.Sim
module Observe = Rk86_observe.Observe

(* [f] folded over the events of the profile as [drive] runs the machine; [each] sees every cycle of
   the bench before its events *)
let observe ?watch ?rom ?ram ?(each = ignore) ~init ~f drive =
  let trace =
    Live.trace (fun record ->
        let on_cycle t =
          each t;
          record t
        in
        drive (Sim.create ?rom ?ram ~on_cycle ()))
  in
  match Observe.fold ?watch Rk86_observe.Bindings.top trace ~init ~f with
  | Ok r -> r
  | Error l -> failwith (String.concat "\n" l)

(* out/rk86/private of the source tree, which no upload takes *)
let private_directory name =
  let root =
    match Sys.getenv_opt "INSIDE_DUNE" with
    | Some build -> Filename.dirname (Filename.dirname build)
    | None -> failwith "private_directory: not under dune"
  in
  List.fold_left
    (fun dir part ->
      let dir = Filename.concat dir part in
      if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
      dir)
    root
    [ "out"; "rk86"; "private"; name ]
