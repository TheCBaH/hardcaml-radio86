(* The constructor of each backend on the CI image: it builds, runs 1,000 clocks and decodes. *)
let run () =
  List.iter
    (fun ((name, _) as engine) ->
      let r, seconds =
        Runs.time (fun () ->
            let r = Runs.create ~tier:Console engine in
            ignore (Runs.step r ~clocks:1000);
            ignore (Runs.finish r);
            r)
      in
      if r.cycle () <> 1000 then failwith (name ^ ": 1,000 clocks were not run");
      Printf.printf "constructor %s: 1000 clocks, %.1f s\n%!" name seconds)
    Runs.all
