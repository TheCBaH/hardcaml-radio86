(* an int has 32 bits under js_of_ocaml and Melange: the constants are written as Int32, the sums are
   taken modulo 2^32 and the digest is printed by halves *)
let m = (0xffff lsl 16) lor 0xffff
let words = Array.map (fun x -> Int32.to_int x land m)
let rotl x n = (x lsl n) lor (x lsr (32 - n)) land m

let hex s =
  let n = String.length s in
  (* the padding: 80, zeros up to eight bytes short of a block, the length in bits *)
  let data = Bytes.make ((((n + 8) / 64) + 1) * 64) '\000' in
  Bytes.blit_string s 0 data 0 n;
  Bytes.set data n '\x80';
  let bits = Int64.shift_left (Int64.of_int n) 3 in
  for i = 0 to 7 do
    let byte = Int64.to_int (Int64.shift_right_logical bits (8 * i)) land 0xff in
    Bytes.set data (Bytes.length data - 1 - i) (Char.chr byte)
  done;
  let h = words [| 0x67452301l; 0xefcdab89l; 0x98badcfel; 0x10325476l; 0xc3d2e1f0l |] in
  let k = words [| 0x5a827999l; 0x6ed9eba1l; 0x8f1bbcdcl; 0xca62c1d6l |] in
  let w = Array.make 80 0 in
  let byte o = Char.code (Bytes.get data o) in
  for block = 0 to (Bytes.length data / 64) - 1 do
    for t = 0 to 15 do
      let o = (block * 64) + (t * 4) in
      w.(t) <- (byte o lsl 24) lor (byte (o + 1) lsl 16) lor (byte (o + 2) lsl 8) lor byte (o + 3)
    done;
    for t = 16 to 79 do
      w.(t) <- rotl (w.(t - 3) lxor w.(t - 8) lxor w.(t - 14) lxor w.(t - 16)) 1
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) in
    let d = ref h.(3) and e = ref h.(4) in
    for t = 0 to 79 do
      let f =
        if t < 20 then !b land !c lor (lnot !b land !d)
        else if t < 40 || t >= 60 then !b lxor !c lxor !d
        else !b land !c lor (!b land !d) lor (!c land !d)
      in
      let next = (rotl !a 5 + (f land m) + !e + k.(t / 20) + w.(t)) land m in
      e := !d;
      d := !c;
      c := rotl !b 30;
      b := !a;
      a := next
    done;
    List.iteri (fun i v -> h.(i) <- (h.(i) + v) land m) [ !a; !b; !c; !d; !e ]
  done;
  let digits w = Printf.sprintf "%04x%04x" ((w lsr 16) land 0xffff) (w land 0xffff) in
  String.concat "" (Array.to_list (Array.map digits h))
