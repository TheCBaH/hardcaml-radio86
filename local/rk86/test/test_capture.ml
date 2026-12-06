(* The RTL's run of the boot case, as the comparison with MAME takes it: only verdicts are printed. *)

open Rk86

let%expect_test "capture_boot" =
  let case =
    match Case.parse (In_channel.with_open_bin "../cases/boot.case" In_channel.input_all) with
    | Ok c -> c
    | Error e -> failwith e
  in
  let c = Capture.run case in
  let events = Mame.events (String.concat "\n" c.lines) in
  Printf.printf "marks: %s\n"
    (String.concat " " (List.filter_map (function Mame.Mark (n, _) -> Some n | _ -> None) events));
  Printf.printf "RAM %d bytes, cursor variables set: %b\n" (String.length c.ram)
    (String.sub c.ram 0x7600 4 <> String.make 4 '\000');
  (* the field the run ends on shows the video RAM as it was at the checkpoint, and is the next of
     the one before it *)
  let shown = ref 0 in
  Array.iteri
    (fun k code -> if code = Char.code c.ram.[0x76d0 + k] land 0x7f then incr shown)
    c.selected;
  Printf.printf "cells showing the RAM: %d of %d, scanned %b\n" !shown (Grid.columns * Grid.rows)
    (not (Array.mem (-1) c.selected || Array.mem (-1) c.previous));
  Printf.printf "attribute cells: %s, finished: %b\n"
    (match List.find_map (function Mame.Odd n -> Some (string_of_int n) | _ -> None) events with
    | Some n -> n
    | None -> "unknown")
    (List.exists (function Mame.Done "ok" -> true | _ -> false) events);
  [%expect
    {|
    marks: f836 prompt getc0 fe63
    RAM 32768 bytes, cursor variables set: true
    cells showing the RAM: 2340 of 2340, scanned true
    attribute cells: 0, finished: true
    |}]
