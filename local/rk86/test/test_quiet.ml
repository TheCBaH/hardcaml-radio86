(* The premise of the batched engine's skipping (local/verilog/rk86_samples_stub.cpp): a clock that
   neither is a CPU or character enable nor follows one changes no register but the dividers and the
   dot shifter, and writes nothing to the RAM. *)
open Hardcaml
module S = Cyclesim.With_interface (Rk86.Top.Simulation) (Rk86.Top.O)

(* what the stub lets go stale *)
let excluded = [ "div9"; "div12"; "dot_phase"; "dot_shift" ]

(* the simulator shows named signals only *)
let all_named inputs =
  let outputs = Rk86.Top.create_simulation inputs in
  let n = ref 0 in
  Signal_graph.iter
    (Signal_graph.create (Rk86.Top.O.to_list outputs))
    ~f:(fun s ->
      if Signal.Type.is_reg s then begin
        incr n;
        ignore Signal.(s -- Printf.sprintf "quiet_reg_%d" !n)
      end);
  outputs

let%expect_test "quiet_clocks" =
  let sim = S.create ~config:Cyclesim.Config.trace_all all_named in
  Rk86.Sim.load sim "";
  let i = Cyclesim.inputs sim in
  let registers =
    List.filter_map
      (fun (s : Cyclesim.Traced.internal_signal) ->
        if not (Signal.Type.is_reg s.signal) then None
        else Some (Signal.names s.signal, Option.get (Cyclesim.lookup_reg sim s)))
      (Cyclesim.traced sim).internal_signals
  in
  let named name = List.find (fun (names, _) -> List.mem name names) registers |> snd in
  let div9 = named "div9" and div12 = named "div12" in
  List.iter (fun name -> ignore (named name)) excluded;
  let checked =
    Array.of_list
      (List.filter
         (fun (names, _) -> not (List.exists (fun n -> List.mem n excluded) names))
         registers)
  in
  let we = Option.get (Cyclesim.lookup_node_or_reg_by_name sim "ram_we") in
  let held = Array.map (fun (_, r) -> Cyclesim.Reg.to_bits r) checked in
  let after_enable = ref false and skipped = ref 0 and changed = Hashtbl.create 8 in
  let clocks = 1_500_000 in
  let set r v = r := Bits.of_int ~width:(Bits.width !r) v in
  for n = 0 to clocks - 1 do
    set i.sys.rst_in (if n < 4 || (n >= 900_000 && n < 900_004) then 1 else 0);
    (* a key held for a while, then a second RESET *)
    set i.sys.keyboard.keys (if n >= 700_000 && n < 800_000 then 1 lsl 40 else 0);
    let enable = Cyclesim.Reg.to_int div9 = 8 || Cyclesim.Reg.to_int div12 = 11 in
    let skip = (not enable) && (not !after_enable) && Bits.to_int !(i.sys.rst_in) = 0 in
    if skip then Array.iteri (fun k (_, r) -> held.(k) <- Cyclesim.Reg.to_bits r) checked;
    Cyclesim.cycle sim;
    if skip then begin
      incr skipped;
      if Cyclesim.Node.to_int we = 1 then Hashtbl.replace changed [ "ram_we" ] ();
      Array.iteri
        (fun k (names, r) ->
          if not (Bits.equal held.(k) (Cyclesim.Reg.to_bits r)) then
            Hashtbl.replace changed names ())
        checked
    end;
    after_enable := enable
  done;
  Printf.printf "registers checked: %d\n" (Array.length checked);
  Printf.printf "skipped over half: %b\n" (2 * !skipped > clocks);
  Printf.printf "changed on a skipped clock: %d\n" (Hashtbl.length changed);
  [%expect
    {|
    registers checked: 103
    skipped over half: true
    changed on a skipped clock: 0
    |}]
