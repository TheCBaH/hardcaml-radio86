(* an int has 32 bits under js_of_ocaml and Melange: the constants are written as Int32, the sums are
   taken modulo 2^32 and the digest is printed by halves *)
let m = (0xffff lsl 16) lor 0xffff
let words = Array.map (fun x -> Int32.to_int x land m)

let k =
  words
    [|
      0x428a2f98l;
      0x71374491l;
      0xb5c0fbcfl;
      0xe9b5dba5l;
      0x3956c25bl;
      0x59f111f1l;
      0x923f82a4l;
      0xab1c5ed5l;
      0xd807aa98l;
      0x12835b01l;
      0x243185bel;
      0x550c7dc3l;
      0x72be5d74l;
      0x80deb1fel;
      0x9bdc06a7l;
      0xc19bf174l;
      0xe49b69c1l;
      0xefbe4786l;
      0x0fc19dc6l;
      0x240ca1ccl;
      0x2de92c6fl;
      0x4a7484aal;
      0x5cb0a9dcl;
      0x76f988dal;
      0x983e5152l;
      0xa831c66dl;
      0xb00327c8l;
      0xbf597fc7l;
      0xc6e00bf3l;
      0xd5a79147l;
      0x06ca6351l;
      0x14292967l;
      0x27b70a85l;
      0x2e1b2138l;
      0x4d2c6dfcl;
      0x53380d13l;
      0x650a7354l;
      0x766a0abbl;
      0x81c2c92el;
      0x92722c85l;
      0xa2bfe8a1l;
      0xa81a664bl;
      0xc24b8b70l;
      0xc76c51a3l;
      0xd192e819l;
      0xd6990624l;
      0xf40e3585l;
      0x106aa070l;
      0x19a4c116l;
      0x1e376c08l;
      0x2748774cl;
      0x34b0bcb5l;
      0x391c0cb3l;
      0x4ed8aa4al;
      0x5b9cca4fl;
      0x682e6ff3l;
      0x748f82eel;
      0x78a5636fl;
      0x84c87814l;
      0x8cc70208l;
      0x90befffal;
      0xa4506cebl;
      0xbef9a3f7l;
      0xc67178f2l;
    |]

let rotr x n = (x lsr n) lor (x lsl (32 - n)) land m

type t = {
  h : int array;
  w : int array;
  block : Bytes.t;
  mutable fill : int;  (** bytes of [block] waiting for the rest *)
  mutable length : int64;
}

let init () =
  {
    h =
      words
        [|
          0x6a09e667l;
          0xbb67ae85l;
          0x3c6ef372l;
          0xa54ff53al;
          0x510e527fl;
          0x9b05688cl;
          0x1f83d9abl;
          0x5be0cd19l;
        |];
    w = Array.make 64 0;
    block = Bytes.create 64;
    fill = 0;
    length = 0L;
  }

(* the 64 bytes of [b] from [off] *)
let compress { h; w; _ } b off =
  for t = 0 to 15 do
    let o = off + (t * 4) in
    w.(t) <-
      (Char.code (Bytes.get b o) lsl 24)
      lor (Char.code (Bytes.get b (o + 1)) lsl 16)
      lor (Char.code (Bytes.get b (o + 2)) lsl 8)
      lor Char.code (Bytes.get b (o + 3))
  done;
  for t = 16 to 63 do
    let s0 = rotr w.(t - 15) 7 lxor rotr w.(t - 15) 18 lxor (w.(t - 15) lsr 3) in
    let s1 = rotr w.(t - 2) 17 lxor rotr w.(t - 2) 19 lxor (w.(t - 2) lsr 10) in
    w.(t) <- (w.(t - 16) + s0 + w.(t - 7) + s1) land m
  done;
  let a = ref h.(0) and bb = ref h.(1) and c = ref h.(2) and d = ref h.(3) in
  let e = ref h.(4) and f = ref h.(5) and g = ref h.(6) and hh = ref h.(7) in
  for t = 0 to 63 do
    let s1 = rotr !e 6 lxor rotr !e 11 lxor rotr !e 25 in
    let ch = !e land !f lxor (lnot !e land m land !g) in
    let t1 = (!hh + s1 + ch + k.(t) + w.(t)) land m in
    let s0 = rotr !a 2 lxor rotr !a 13 lxor rotr !a 22 in
    let maj = !a land !bb lxor (!a land !c) lxor (!bb land !c) in
    let t2 = (s0 + maj) land m in
    hh := !g;
    g := !f;
    f := !e;
    e := (!d + t1) land m;
    d := !c;
    c := !bb;
    bb := !a;
    a := (t1 + t2) land m
  done;
  h.(0) <- (h.(0) + !a) land m;
  h.(1) <- (h.(1) + !bb) land m;
  h.(2) <- (h.(2) + !c) land m;
  h.(3) <- (h.(3) + !d) land m;
  h.(4) <- (h.(4) + !e) land m;
  h.(5) <- (h.(5) + !f) land m;
  h.(6) <- (h.(6) + !g) land m;
  h.(7) <- (h.(7) + !hh) land m

let feed c b off len =
  c.length <- Int64.add c.length (Int64.of_int len);
  let rec go off len =
    if len > 0 then
      if c.fill = 0 && len >= 64 then begin
        compress c b off;
        go (off + 64) (len - 64)
      end
      else begin
        let n = min len (64 - c.fill) in
        Bytes.blit b off c.block c.fill n;
        c.fill <- c.fill + n;
        if c.fill = 64 then begin
          compress c c.block 0;
          c.fill <- 0
        end;
        go (off + n) (len - n)
      end
  in
  go off len

let finish c =
  let bits = Int64.shift_left c.length 3 in
  (* the padding: 80, zeros up to eight bytes short of a block, the length in bits *)
  let pad = Bytes.make (((119 - c.fill) mod 64) + 9) '\000' in
  Bytes.set pad 0 '\x80';
  for i = 0 to 7 do
    let byte = Int64.to_int (Int64.shift_right_logical bits (8 * i)) land 0xff in
    Bytes.set pad (Bytes.length pad - 1 - i) (Char.chr byte)
  done;
  feed c pad 0 (Bytes.length pad);
  let digits w = Printf.sprintf "%04x%04x" ((w lsr 16) land 0xffff) (w land 0xffff) in
  String.concat "" (Array.to_list (Array.map digits c.h))

let hex s =
  let c = init () in
  feed c (Bytes.unsafe_of_string s) 0 (String.length s);
  finish c
