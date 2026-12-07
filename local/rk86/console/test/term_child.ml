(* The program of the terminal tests that must not run in the test runner: it enters the terminal and
   then ends in the way its argument says. *)
open Rk86_console_lib

let wait t =
  while true do
    ignore (Term.poll ~timeout:0.5 t)
  done

let () =
  match Sys.argv.(1) with
  | "run" -> (
      try
        Term.run ~kitty:On (fun t ->
            Term.write t "ready";
            failwith "boom")
      with Failure _ -> Unix._exit 3)
  | scenario -> (
      let t = Term.start ~kitty:On () in
      Term.write t "ready";
      match scenario with "exit" -> exit 0 | "exn" -> failwith "boom" | _ -> wait t)
