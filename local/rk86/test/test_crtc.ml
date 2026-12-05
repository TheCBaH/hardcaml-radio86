(* The minimal CRTC alone, with a character clock on every clock. The parameter bytes are the
   monitor's. *)
open Hardcaml
module Crtc = Rk86.Crtc_min
module Sim = Cyclesim.With_interface (Crtc.I) (Crtc.O)

let get r = Bits.to_int !r
let set r v = r := Bits.of_int ~width:(Bits.width !r) v

type t = {
  sim : (Bits.t ref Crtc.I.t, Bits.t ref Crtc.O.t) Cyclesim.t;
  i : Bits.t ref Crtc.I.t;
  o : Bits.t ref Crtc.O.t;
}

let start () =
  let sim = Sim.create Crtc.create in
  let i = Cyclesim.inputs sim in
  set i.tick 1;
  { sim; i; o = Cyclesim.outputs ~clock_edge:Before sim }

let clock t = Cyclesim.cycle t.sim

(* a write that commits on one clock; whether it was flagged *)
let write t a0 byte =
  set t.i.a0 a0;
  set t.i.wdata byte;
  set t.i.write 1;
  clock t;
  set t.i.write 0;
  get t.o.unsupported = 1

(* a status read that commits on one clock, and the byte it accepts *)
let status t =
  set t.i.a0 1;
  set t.i.read 1;
  clock t;
  set t.i.read 0;
  get t.o.rdata

(* the byte on the bus, without a read *)
let peek t =
  set t.i.a0 1;
  clock t;
  get t.o.rdata

let program ?(start = true) t =
  ignore (write t 1 0x00);
  List.iter (fun p -> ignore (write t 0 p)) [ 0x4d; 0x1d; 0x99; 0x93 ];
  if start then ignore (write t 1 0x27)

(* clocks until IR shows, with the raster position it shows at *)
let until_ir ?(budget = 100_000) t =
  let rec go n =
    if n > budget then None
    else if peek t land (1 lsl Crtc.ir_bit) <> 0 then
      Some (n, get t.o.row, get t.o.line, get t.o.column)
    else go (n + 1)
  in
  go 1

let%expect_test "ir_phase_min" =
  let t = start () in
  program t;
  let show = function
    | Some (n, row, line, column) ->
        Printf.printf "IR after %d clocks at row %d line %d column %d (scan line %d)\n" n row line
          column
          ((row * 10) + line)
    | None -> print_endline "no IR"
  in
  show (until_ir t);
  let accepted = status t in
  Printf.printf "read %02x, then %02x\n" accepted (peek t);
  show (until_ir t);
  (* without Start Display, and after a Reset command, there is no IE *)
  let t = start () in
  program ~start:false t;
  show (until_ir t);
  program t;
  ignore (until_ir t);
  ignore (write t 1 0x00);
  Printf.printf "after a Reset command: %02x\n" (peek t);
  show (until_ir t);
  [%expect
    {|
    IR after 24935 clocks at row 29 line 0 column 0 (scan line 290)
    read 64, then 44
    IR after 26658 clocks at row 29 line 0 column 0 (scan line 290)
    no IR
    after a Reset command: 00
    no IR
    |}]

let%expect_test "status_read_same_edge" =
  let t = start () in
  program t;
  let n = match until_ir t with Some (n, _, _, _) -> n | None -> failwith "no IR" in
  let field = 86 * 310 in
  let t = start () in
  program t;
  for _ = 1 to n - 2 do
    clock t
  done;
  (* the read commits on the clock that sets IR; the byte it accepts is the one before that edge *)
  let accepted = status t in
  let after = peek t in
  Printf.printf "accepted %02x, then %02x, at row %d line %d column %d\n" accepted after
    (get t.o.row) (get t.o.line) (get t.o.column);
  ignore (status t);
  (match until_ir ~budget:field t with
  | Some (n, _, _, _) -> Printf.printf "the next IR within a field: %b\n" (n <= field)
  | None -> print_endline "no IR in a field");
  [%expect
    {|
    accepted 44, then 64, at row 29 line 0 column 0
    the next IR within a field: true
    |}]

let%expect_test "crtc_commands" =
  let t = start () in
  let show what flagged = Printf.printf "%-28s flagged %b\n" what flagged in
  program t;
  show "load cursor" (write t 1 0x80);
  show "cursor column" (write t 0 0x08);
  show "cursor row" (write t 0 0x03);
  show "a third parameter" (write t 0 0x00);
  show "stop display" (write t 1 0x40);
  show "preset counters" (write t 1 0xe0);
  set t.i.a0 0;
  set t.i.read 1;
  clock t;
  show "light pen read" (get t.o.unsupported = 1);
  [%expect
    {|
    load cursor                  flagged false
    cursor column                flagged false
    cursor row                   flagged false
    a third parameter            flagged true
    stop display                 flagged true
    preset counters              flagged true
    light pen read               flagged true
    |}]
