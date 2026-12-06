let m = 0xffffffff
let rotl x n = (x lsl n) lor (x lsr (32 - n)) land m

let hex s =
  let n = String.length s in
  (* the padding: 80, zeros up to eight bytes short of a block, the length in bits *)
  let data = Bytes.make ((((n + 8) / 64) + 1) * 64) '\000' in
  Bytes.blit_string s 0 data 0 n;
  Bytes.set data n '\x80';
  Bytes.set_int64_be data (Bytes.length data - 8) (Int64.of_int (8 * n));
  let h = [| 0x67452301; 0xefcdab89; 0x98badcfe; 0x10325476; 0xc3d2e1f0 |] in
  let w = Array.make 80 0 in
  for block = 0 to (Bytes.length data / 64) - 1 do
    for t = 0 to 15 do
      w.(t) <- Int32.to_int (Bytes.get_int32_be data ((block * 64) + (t * 4))) land m
    done;
    for t = 16 to 79 do
      w.(t) <- rotl (w.(t - 3) lxor w.(t - 8) lxor w.(t - 14) lxor w.(t - 16)) 1
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) in
    let d = ref h.(3) and e = ref h.(4) in
    for t = 0 to 79 do
      let f, k =
        if t < 20 then (!b land !c lor (lnot !b land !d), 0x5a827999)
        else if t < 40 then (!b lxor !c lxor !d, 0x6ed9eba1)
        else if t < 60 then (!b land !c lor (!b land !d) lor (!c land !d), 0x8f1bbcdc)
        else (!b lxor !c lxor !d, 0xca62c1d6)
      in
      let next = (rotl !a 5 + (f land m) + !e + k + w.(t)) land m in
      e := !d;
      d := !c;
      c := rotl !b 30;
      b := !a;
      a := next
    done;
    List.iteri (fun i v -> h.(i) <- (h.(i) + v) land m) [ !a; !b; !c; !d; !e ]
  done;
  String.concat "" (Array.to_list (Array.map (Printf.sprintf "%08x") h))
