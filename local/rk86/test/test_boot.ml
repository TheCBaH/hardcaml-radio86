(* The monitor booting on the test top. Nothing printed holds ROM bytes: addresses, counts and device
   writes only. *)
open Rig

let monitor = Rk86.Roms.monitor

let%expect_test "shadow_boot" =
  (* RAM full of rst 7: a read of it would not look like the monitor *)
  let t = Sim.create ~ram:(String.make Rk86.Ram.words '\xff') () in
  let fetched = ref (-1) and read = ref [] in
  until t (fun t ->
      if get t.o.pins.sync = 1 && get t.o.pins.dout = 0xa2 then fetched := get t.o.pins.a;
      (match commit t with
      | Some c when not c.write ->
          let shadow = get t.o.obs_shadow in
          let rom = c.data = byte monitor (c.addr land 0x7ff) in
          read := (c, shadow, rom, c.addr = !fetched) :: !read
      | _ -> ());
      List.length !read = 4);
  let after =
    Sim.cycle t;
    get t.o.obs_shadow
  in
  let read = List.rev !read in
  List.iter
    (fun (c, shadow, rom, fetch) ->
      Printf.printf "read %04x%s: the ROM's byte %b, shadow %d\n" c.addr
        (if fetch then " (a fetch)" else "")
        rom shadow)
    read;
  (match List.map (fun (c, _, _, _) -> c.data) read with
  | 0xc3 :: lo :: hi :: _ -> Printf.printf "0000: JMP %04X\n" ((hi * 256) + lo)
  | _ -> print_endline "0000: not a jump");
  Printf.printf "shadow after that read: %d\n" after;
  [%expect
    {|
    read 0000 (a fetch): the ROM's byte true, shadow 1
    read 0001: the ROM's byte true, shadow 1
    read 0002: the ROM's byte true, shadow 1
    read f836 (a fetch): the ROM's byte true, shadow 1
    0000: JMP F836
    shadow after that read: 0
    |}]
