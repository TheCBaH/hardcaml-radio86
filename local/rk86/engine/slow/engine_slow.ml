(* The slow tests of the engines: native backends, so outside runtest (alias rk86_engine_slow). *)
module Private = Rk86_engine.Private
module Out_root = Rk86_live.Out_root

let die fmt =
  Printf.ksprintf
    (fun s ->
      prerr_endline s;
      exit 2)
    fmt

let () =
  match Array.to_list Sys.argv with
  | [ _; "--failing"; backend; work ] -> Failure.build backend work
  | [ _; "--actions" ] ->
      Actions.schedule ();
      Actions.idle ();
      Actions.launch ();
      Actions.tape_over_nonzero ()
  | [ _; "--tape" ] -> Actions.tape_over_nonzero ()
  | [ _; "--oracle" ] -> Oracle.run ()
  | [ _; "--game-keys" ] -> Game_keys.run ()
  | [ _; "--skipping" ] -> Skipping.run ()
  | [ _; "--measure" ] -> Console.measure ()
  | [ _; "--replay" ] -> Console.replay ()
  | [ _; "--console" ] -> Console.run ()
  | [ _; "--console"; only ] -> Console.run ~only ()
  | [ _; "--rom-scan"; rom_scan; "--summary-check"; summary_check; "--checker"; checker ] ->
      let private_tree = Out_root.private_tree () in
      (match Private.check_tmpdir ~private_tree with
      | Ok _ -> ()
      | Error m -> die "%s\n(make rk86-engine-test sets it)" m);
      Failure.run ~private_tree ~rom_scan ~upload:(Filename.concat (Out_root.resolve ()) "upload");
      Constructors.run ();
      Parity.boundary ();
      Parity.parity ();
      Parity.stops ();
      Actions.schedule ();
      Actions.idle ();
      Actions.launch ();
      Actions.tape_over_nonzero ();
      Console.run ();
      Console.replay ();
      Game_keys.run ();
      Skipping.run ();
      Throughput.run ~out:(Out_root.resolve ()) ~summary_check ~checker
  | _ ->
      die
        "usage: engine_slow --rom-scan <rom-scan.sh> --summary-check <summary-check.sh> --checker \
         <rk86_summary_check.exe>"
