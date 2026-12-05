(* The cycle plan of every opcode against Rivet's descriptor table: its length in bytes, its T-states
   with the condition false and true, and the layout of the cycles (one fetch first, one halt cycle
   after HLT only). *)
open I8080_rtl

let%expect_test "length and T-states of all 256 opcodes equal Rivet's table" =
  let bad = ref [] in
  for op = 0 to 255 do
    let t = Rivet_i8080_ops.timings.(op) in
    let untaken, taken = Plan.tstates op in
    if Plan.length op <> t.length || untaken <> t.tstates || taken <> t.taken then
      bad :=
        Printf.sprintf "%02x: plan %d bytes %d/%d T, Rivet %d bytes %d/%d T" op (Plan.length op)
          untaken taken t.length t.tstates t.taken
        :: !bad
  done;
  List.iter print_endline (List.rev !bad);
  Printf.printf "%d differences\n" (List.length !bad);
  [%expect {| 0 differences |}]

let%expect_test "every plan starts with a fetch; only HLT has a halt cycle; at most five cycles" =
  let bad = ref 0 in
  for op = 0 to 255 do
    let cs = Plan.cycles op in
    let fetch_first = match cs with c :: _ -> c.Plan.status = 0xa2 | [] -> false in
    let halts = List.length (List.filter (fun c -> c.Plan.status = 0x8a) cs) in
    if
      (not fetch_first) || (halts <> if op = 0x76 then 1 else 0) || List.length cs > Plan.max_cycles
    then incr bad
  done;
  Printf.printf "%d malformed\n" !bad;
  [%expect {| 0 malformed |}]

let%expect_test "write cycles say what they drive, reads drive nothing; every micro-op is used" =
  let bad = ref 0 and used = Hashtbl.create 64 in
  for op = 0 to 255 do
    List.iter
      (fun (c : Plan.cycle) ->
        Hashtbl.replace used c.uop ();
        let writes = c.status land 0x02 = 0 in
        if writes = (c.wsrc = Plan.W_none) then incr bad)
      (Plan.cycles op)
  done;
  let unused = List.filter (fun u -> not (Hashtbl.mem used u)) Plan.uops in
  Printf.printf "%d mismatched, %d unused, codes fit: %b %b\n" !bad (List.length unused)
    (List.length Plan.uops <= 1 lsl Plan.uop_bits)
    (List.length Plan.wsrcs <= 1 lsl Plan.wsrc_bits);
  [%expect {| 0 mismatched, 0 unused, codes fit: true true |}]
