(* The stub of the loadable-ROM build (W5.2): the monitor and the font come in at rk86_create and are
   checked by SHA-1, and they persist across RESET and a load. Only verdicts are printed, and the exit
   status says whether they held. *)
open Ctypes
module Abi = Rk86_engine_batched.Abi
module Private = Rk86_engine.Private
module Roms = Rk86.Roms

let lib =
  Private.with_captured_output ~log:(Private.log "loadable-check") (fun () ->
      Abi.load_loadable ~cache:true ~test:false)

let bytes s =
  let a = CArray.make char (String.length s) in
  String.iteri (CArray.set a) s;
  a

let no_bytes = from_voidp char null
let failed = ref false

let verdict what ok =
  Printf.printf "%s: %b\n" what ok;
  if not ok then failed := true

let change s at f = String.mapi (fun i c -> if i = at then f c else c) s
let flip c = Char.chr (Char.code c lxor 1)

(* an engine of the console tier with one role and a RAM image that is not zeros *)
let image = String.init Rk86.Ram.words (fun a -> Char.chr (a * 5 land 0xff))

let create ?monitor ?font () =
  let keep = CArray.make int 1 and watch = CArray.make uint16_t 1 in
  CArray.set keep 0 0;
  let ram = bytes image in
  let pick = function Some s -> (CArray.start (bytes s), Some s) | None -> (no_bytes, None) in
  let m, _ = pick monitor and f, _ = pick font in
  let h = lib.create 1 (CArray.start keep) 1 (CArray.start watch) 0 (CArray.start ram) m f in
  if is_null h then None else Some h

let reads h lo hi = String.init (hi - lo) (fun k -> Char.chr (lib.rom h (lo + k) land 0xff))
let monitor_of h = reads h 0 0x800
let font_of h = reads h 0x10000 0x10400

let ram_is_image h =
  let same = ref true in
  String.iteri (fun a c -> if lib.ram h a <> Char.code c then same := false) image;
  !same

let batch h clocks =
  let length = Int64.to_int (lib.run h (Int64.of_int clocks) 0) in
  Ctypes.string_from_ptr (lib.batch h) ~length

let () =
  let roms = (Roms.monitor, Roms.font) in
  (match create ~monitor:(fst roms) ~font:(snd roms) () with
  | None -> verdict "the checked monitor and font are taken" false
  | Some h ->
      verdict "the checked monitor and font are taken" true;
      verdict "the model's monitor is the one given" (monitor_of h = Roms.monitor);
      verdict "the model's font is the one given" (font_of h = Roms.font);
      verdict "the RAM is the image" (ram_is_image h);
      verdict "nothing is read between the monitor and the font"
        (lib.rom h 0x800 = -1 && lib.rom h 0xffff = -1);
      verdict "nothing is read past the font" (lib.rom h 0x10400 = -1);
      (* RESET and a load restore the RAM and the CPU, not the ROMs *)
      ignore (batch h 200_000);
      let cycle () = lib.cycle h in
      verdict "a reset is queued" (lib.action h (cycle ()) 1 0L 0L = 0);
      ignore (batch h 50_000);
      verdict "the ROMs survive RESET" (monitor_of h = Roms.monitor && font_of h = Roms.font);
      let tape = String.init Rk86.Ram.words (fun a -> Char.chr (a * 3 land 0xff)) in
      let index = lib.stage h (CArray.start (bytes tape)) "tape" in
      verdict "a load is queued" (lib.action h (cycle ()) 2 (Int64.of_int index) 0L = 0);
      ignore (batch h 100_000);
      verdict "the ROMs survive a load" (monitor_of h = Roms.monitor && font_of h = Roms.font);
      (* below the monitor's variables and the screen, which it writes as it boots *)
      verdict "and the RAM is the tape's"
        (let same = ref true in
         String.iteri
           (fun a c -> if a < 0x7000 && lib.ram h a <> Char.code c then same := false)
           tape;
         !same);
      lib.close h);
  (* Emu80's file, which has E0 at 090, is taken and restored *)
  (match create ~monitor:(change Roms.monitor 0x90 (fun _ -> '\xe0')) ~font:Roms.font () with
  | None -> verdict "Emu80's monitor file is taken" false
  | Some h ->
      verdict "Emu80's monitor file is taken" true;
      verdict "and restored at 090" (monitor_of h = Roms.monitor);
      lib.close h);
  (* no font is a font of zeros *)
  (match create ~monitor:Roms.monitor () with
  | None -> verdict "a monitor without a font is taken" false
  | Some h ->
      verdict "a monitor without a font is taken" true;
      verdict "and its font is zeros" (font_of h = String.make 0x400 '\000');
      verdict "and its monitor is the one given" (monitor_of h = Roms.monitor);
      lib.close h);
  let refused what monitor font =
    match create ?monitor ?font () with
    | None -> verdict what true
    | Some h ->
        lib.close h;
        verdict what false
  in
  refused "a monitor with another byte is refused"
    (Some (change Roms.monitor 0 flip))
    (Some Roms.font);
  refused "Emu80's file with another byte is refused"
    (Some (change (change Roms.monitor 0x90 (fun _ -> '\xe0')) 1 flip))
    (Some Roms.font);
  refused "the monitor's restored byte alone is refused"
    (Some (change Roms.monitor 0x90 flip))
    (Some Roms.font);
  refused "no monitor is refused" None (Some Roms.font);
  refused "a font with another byte is refused" (Some Roms.monitor) (Some (change Roms.font 7 flip));
  refused "a font of zeros is refused" (Some Roms.monitor) (Some (String.make 0x400 '\000'));
  if !failed then exit 1
