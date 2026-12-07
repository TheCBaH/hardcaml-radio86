(* Keys of the map typed to the monitor on the machine through the injector: the bytes it takes are
   those of the characters (the table's check against the ROM is in test_keymap). *)
open Rk86_console_lib
module H = Rk86_console_machine.Harness.Cyclesim

let%expect_test "keymap on the machine" =
  let h = H.create () in
  H.run_until h (fun h -> H.fetches h Rk86_console_machine.Harness.getc <> []);
  let p = Term.Parser.create () in
  let km = ref (Keymap.create ~releases:false ()) in
  List.iter
    (fun ev ->
      let k, outs = Keymap.feed !km ev in
      km := k;
      List.iter (function Keymap.Request r -> H.request h r | _ -> failwith "not a request") outs)
    (Term.Parser.feed p ~now:0. "\"@a\003");
  H.run_until ~limit:40_000_000 h (fun h -> List.length (H.accepted h) = 4 && H.phase h = "idle");
  let took = List.map snd (H.taken_bytes h) in
  print_endline (if took = [ 0x22; 0x40; 0x41; 0x03 ] then "keymap typing: ok" else "FAILED");
  [%expect {| keymap typing: ok |}]
