(* What the Cyclesim engine reads of the machine: the RAM, and neither the ROM nor the shadow flag. *)
module E = Rk86_engine.Cyclesim_engine

let%expect_test "the accessors of the reference engine" =
  let e = E.create ~tier:Console ~image:"" () in
  Printf.printf "ram %b, rom %b, shadowed %b\n"
    (Option.is_some (E.ram e))
    (Option.is_some (E.rom e))
    (Option.is_some (E.shadowed e));
  [%expect {| ram true, rom false, shadowed false |}]
