let () =
  match Sys.argv with
  | [| _; "--ram-member" |] -> print_endline Rk86_model.ram_member
  | [| _; dir |] -> Rk86_model.generate ~dir ~verilog:(Rk86_model.verilog ()) ()
  | _ ->
      prerr_endline "usage: rk86_gen_model <existing directory> | --ram-member";
      exit 2
