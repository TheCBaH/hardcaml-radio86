(* A synchronous ROM, timed as the RAM is: the byte at [addr] is registered at the end of a clock with
   [rd]. The contents are constants of the circuit, so its Verilog holds them. *)
open Hardcaml
open Signal

let create ~clock ~contents ~rd ~addr =
  if String.length contents <> 1 lsl width addr then invalid_arg "Rom.create: size of the contents";
  let byte k = of_int ~width:8 (Char.code contents.[k]) in
  reg (Reg_spec.create ~clock ()) ~enable:rd (mux addr (List.init (String.length contents) byte))
