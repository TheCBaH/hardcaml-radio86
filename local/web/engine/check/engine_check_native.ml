module Env = struct
  let args = List.tl (Array.to_list Sys.argv)
  let read file = In_channel.with_open_bin file In_channel.input_all
  let caps = Callscript.all_caps
  let now_ms () = Unix.gettimeofday () *. 1000.
end

module Engine = Rk86_engine_batched.Make (struct
  let options = { Rk86_engine_batched.default with test = true }
end)

module Check = Rk86_engine_check.Make (Engine) (Env)

let check what ok =
  Printf.printf "%s: %b\n" what ok;
  if not ok then exit 1

(* what the batched engine's ROM and shadow flag say, against the monitor of the build and the fetches
   the decoder completes *)
let memory () =
  let module Fixture = Rk86_engine_fixture.Fixture in
  let create () = Engine.create ~tier:Full ~image:"" () in
  let e = create () in
  let rom = Option.get (Engine.rom e) in
  check "the ROM is the monitor" (String.init 0x800 (fun a -> Char.chr (rom a)) = Rk86.Roms.monitor);
  check "F890 is F0" (rom 0x90 = 0xf0 && Rk86.Roms.monitor.[0x90] = '\xf0');
  check "no byte past it" ((try ignore (rom 0x800) with Invalid_argument _ -> ()) = ());
  let feed, _ =
    Fixture.fold_decode (Rk86_engine.Decode.create ~resolve:Fixture.images (Engine.header e))
  in
  let events = feed (Engine.run e ~clocks:20_000 ()) in
  let f = List.find (fun (f : Fixture.fetch) -> f.addr >= 0xf000) (Fixture.fetches events) in
  let e = create () in
  let state () = Option.get (Engine.shadowed e) in
  let until c =
    let n = c - Rk86_clock.to_int (Engine.cycle e) in
    if n > 0 then ignore (Engine.run e ~clocks:n ())
  in
  check "shadowed from the cold boot" (state ());
  until (Rk86_clock.to_int f.first);
  check "still at the SYNC of the first fetch from the ROM" (state ());
  until (Rk86_clock.to_int f.accepted + 1);
  check "released once it is accepted" (not (state ()));
  Engine.apply e Reset;
  ignore (Engine.run e ~clocks:2 ());
  check "restored by RESET" (state ())

let () = match Env.args with [ "memory" ] -> memory () | _ -> Check.main ()
