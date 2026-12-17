open Hardcaml
open Rk86_loadable_bench.Bench

let pattern ~size k = String.init size (fun a -> Char.chr (((a * k) + 1) land 0xff))
let monitor = pattern ~size:2048 7
let font = pattern ~size:1024 13

let same_bytes t name s =
  let ok = ref true in
  String.iteri (fun a c -> if byte t name a <> Char.code c then ok := false) s;
  !ok

let%expect_test "the ports" =
  let inputs roms =
    Circuit.inputs (Rk86.Top.circuit_loaded ~roms ())
    |> List.map (fun s -> (List.hd (Signal.names s), Signal.width s))
    |> List.filter (fun (n, _) -> String.starts_with ~prefix:"rom_" n)
    |> List.sort compare
  in
  let show roms = List.iter (fun (n, w) -> Printf.printf "%s %d\n" n w) (inputs roms) in
  print_endline "constant:";
  show Constant;
  print_endline "loadable:";
  show Loadable;
  [%expect
    {|
    constant:
    loadable:
    rom_addr 11
    rom_data 8
    rom_en 1
    rom_sel 1
    |}]

let%expect_test "the loader writes each of the two memories" =
  let t = create ~loadable:true () in
  start ~roms:(monitor, font) t;
  Printf.printf "monitor %b, font %b\n"
    (same_bytes t Rk86.Rom.monitor_name monitor)
    (same_bytes t Rk86.Rom.font_name font);
  (* a write to the font above its 1 KiB, and to the monitor with the font selected, change nothing *)
  let r = Option.get t.roms in
  let poke ~sel ~addr data =
    set r.sel sel;
    set r.addr addr;
    set r.data data;
    set r.en 1;
    cycle t;
    set r.en 0
  in
  poke ~sel:1 ~addr:0x400 0xaa;
  poke ~sel:1 ~addr:0x7ff 0xaa;
  Printf.printf "monitor %b, font %b\n"
    (same_bytes t Rk86.Rom.monitor_name monitor)
    (same_bytes t Rk86.Rom.font_name font);
  poke ~sel:0 ~addr:0x123 0x55;
  Printf.printf "monitor byte %02x, font byte %02x\n"
    (byte t Rk86.Rom.monitor_name 0x123)
    (byte t Rk86.Rom.font_name 0x123);
  [%expect
    {|
    monitor true, font true
    monitor true, font true
    monitor byte 55, font byte c8
    |}]

let%expect_test "RESET does not clear the ROMs and the RAM loader cannot reach them" =
  let t = create ~loadable:true () in
  let ram = pattern ~size:Rk86.Ram.words 3 in
  start ~ram ~roms:(monitor, font) t;
  let intact () =
    Printf.printf "monitor %b, font %b, ram %b\n"
      (same_bytes t Rk86.Rom.monitor_name monitor)
      (same_bytes t Rk86.Rom.font_name font)
      (same_bytes t Rk86.Ram.name ram)
  in
  clocks t 100;
  set t.sys.rst_in 1;
  clocks t 50;
  set t.sys.rst_in 0;
  clocks t 100;
  intact ();
  (* the RAM loader over every address of the RAM and of the ROMs' loader *)
  write_ram t (String.make Rk86.Ram.words '\xff');
  Printf.printf "monitor %b, font %b, ram %b\n"
    (same_bytes t Rk86.Rom.monitor_name monitor)
    (same_bytes t Rk86.Rom.font_name font)
    (same_bytes t Rk86.Ram.name (String.make Rk86.Ram.words '\xff'));
  (* and the ROM loader leaves the RAM *)
  write_roms t ~monitor:(String.make 2048 '\xee') ~font:(String.make 1024 '\xee');
  Printf.printf "monitor %b, font %b, ram %b\n"
    (same_bytes t Rk86.Rom.monitor_name (String.make 2048 '\xee'))
    (same_bytes t Rk86.Rom.font_name (String.make 1024 '\xee'))
    (same_bytes t Rk86.Ram.name (String.make Rk86.Ram.words '\xff'));
  [%expect
    {|
    monitor true, font true, ram true
    monitor true, font true, ram true
    monitor true, font true, ram true
    |}]

let outputs t = List.map ( ! ) (Rk86.Top.O.to_list t.o)

(* the first cycle at which two benches show different outputs, if they do within [n] *)
let first_difference a b n =
  let rec go k =
    if k = n then None
    else begin
      cycle a;
      cycle b;
      if List.for_all2 Bits.equal (outputs a) (outputs b) then go (k + 1) else Some k
    end
  in
  go 0

let%expect_test "the machine with the ROMs loaded is the machine with the constants" =
  let constant = create ~loadable:false () and loadable = create ~loadable:true () in
  start ~ram:(pattern ~size:Rk86.Ram.words 5) constant;
  start ~ram:(pattern ~size:Rk86.Ram.words 5) ~roms:(Rk86.Roms.monitor, Rk86.Roms.font) loadable;
  let n = 300_000 in
  (match first_difference constant loadable n with
  | None -> Printf.printf "equal over %d clocks\n" n
  | Some k -> Printf.printf "differ at clock %d\n" k);
  (* the comparison sees the monitor: without its bytes the machine does something else *)
  let constant = create ~loadable:false () and bare = create ~loadable:true () in
  start constant;
  start bare;
  (match first_difference constant bare 1000 with
  | None -> print_endline "no difference"
  | Some _ -> print_endline "a bare loadable machine differs");
  [%expect {|
    equal over 300000 clocks
    a bare loadable machine differs
    |}]
