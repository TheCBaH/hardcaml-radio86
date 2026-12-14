module Clock = Rk86_clock

type summary = { checkpoints : (string * Clock.t) list; end_ : Clock.t }

let run (module E : Engine.S) ~tier ?watch ?(slice = 250_000) bundle ~on_batch =
  let session = Bundle.session bundle in
  if not (List.exists (fun (l : Session.line) -> l.action = Stop) session.lines) then
    Error "the session log has no stop"
  else if session.header.rom <> Session.rom_identity then
    Error
      (Printf.sprintf "the session is for the ROMs %S, not %S" session.header.rom
         Session.rom_identity)
  else
    let e =
      E.create ~tier ?watch ~images:(Bundle.resolve bundle)
        ~image:(Bundle.resolve bundle ~sha256:session.header.image)
        ()
    in
    Fun.protect
      ~finally:(fun () -> E.close e)
      (fun () ->
        let checkpoints = ref [] in
        List.iter
          (fun ({ cycle; action } : Session.line) ->
            while Clock.O.(E.cycle e < cycle) do
              on_batch (E.run e ~clocks:(Clock.capped cycle (E.cycle e) ~cap:slice) ())
            done;
            match action with
            | Checkpoint name -> checkpoints := (name, cycle) :: !checkpoints
            | Stop -> ()
            | a -> E.apply e a)
          session.lines;
        Ok { checkpoints = List.rev !checkpoints; end_ = E.cycle e })
