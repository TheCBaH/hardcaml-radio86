module Clock = Rk86_clock
module Samples = Rk86_stream.Samples
module Tape = Rk86_spec.Tape
module Session = Rk86_session.Session
module Bundle = Rk86_session.Bundle
module Inject = Rk86_console_core.Inject
module Web_keys = Rk86_web_core.Web_keys

let ok = function Ok x -> x | Error m -> failwith m
let check what b = if not b then failwith what

(* MVI A,'*'; STA 7600; RET *)
let payload = "\x3e\x2a\x32\x00\x76\xc9"

let tape =
  let start = 0x100 in
  let word w = Printf.sprintf "%c%c" (Char.chr (w lsr 8)) (Char.chr (w land 0xff)) in
  "\xe6" ^ word start
  ^ word (start + String.length payload - 1)
  ^ payload ^ "\x00\xe6"
  ^ word (Tape.checksum payload)

module Loop = Rk86_console_core.Loop.Make (Stub.Engine)

let action : Session.action -> string = function
  | Keys _ -> "keys"
  | Reset -> "reset"
  | Load { entry; _ } -> Printf.sprintf "load %04x" entry
  | Stop -> "stop"
  | Checkpoint _ -> "checkpoint"

(* the range the clock implementations share: past 2^31, past 2^32 and up to 2^53 - 1 *)
let clocks () =
  let past31 = Clock.add_int (Clock.of_int 0x7fff_ffff) 1 in
  let past32 = Clock.mul_int (Clock.of_int 0x10000) 0x10000 in
  let top = Option.get (Clock.of_string "9007199254740991") in
  List.iter
    (fun t -> print_endline (Clock.to_string (Clock.of_int64 (Clock.to_int64 t))))
    [ past31; past32; Clock.add past31 past32; Clock.delta top past32; top ];
  Printf.printf "%d %d %b\n"
    (Clock.diff past31 (Clock.of_int 1))
    (Clock.capped top past32 ~cap:1000)
    Clock.O.(past31 < past32)

(* the two Shift keys over a shifted digit *)
let keys () =
  let down t code key =
    let physical, monitor = Option.get (Web_keys.map ~code ~key ~ctrl:false) in
    Web_keys.down t ~code ~physical ~monitor
  in
  let t, a = down Web_keys.empty "ShiftLeft" "Shift" in
  let t, b = down t "Digit2" "@" in
  let t, c = down t "ShiftRight" "Shift" in
  let t, again = down t "Digit2" "@" in
  let t, d = Web_keys.up t ~code:"ShiftLeft" in
  List.iter
    (function
      | Inject.Down { physical; monitor } ->
          Printf.printf "down %s %s\n" (Inject.name physical)
            (Option.fold monitor ~none:"-" ~some:Inject.name)
      | Up k -> print_endline ("up " ^ Inject.name k)
      | Repeat k -> print_endline ("repeat " ^ Inject.name k)
      | _ -> ())
    (a @ b @ c @ again @ d @ snd (Web_keys.blur t))

(* a status past 2^32 and a frame, to their wire values and back *)
let messages ~clock cells =
  let module Protocol = Rk86_web_core.Protocol in
  List.iter
    (fun m ->
      let w = Protocol.from_worker_wire m in
      print_endline (Rk86_web_core.Wire.show w);
      check "the message read back" (Protocol.from_worker_of_wire w = Ok m))
    [
      Status
        {
          cycle = Option.get (Clock.of_string "9007199254740991");
          rate = 0.5;
          tier = Console;
          policy = Game;
          state = `Switching 0.25;
        };
      Protocol.frame ~clock cells;
      Status { cycle = clock; rate = 0.; tier = Full; policy = Monitor; state = `Failed };
    ];
  (* the code points of the glyphs, from string literals that the builds hold differently *)
  let glyphs = Protocol.Glyphs Rk86_web_core.Glyph_atlas.unicode in
  let w = Protocol.from_worker_wire glyphs in
  check "the glyphs read back" (Protocol.from_worker_of_wire w = Ok glyphs);
  Printf.printf "glyphs %s\n" (Session.digest (Rk86_web_core.Wire.show w))

let run () =
  clocks ();
  keys ();
  let t = ok (Tape.parse tape) in
  let image = Tape.image t in
  Printf.printf "tape %04x-%04x\n" t.start t.end_;
  check "the image" (String.sub image t.start (String.length payload) = payload);
  List.iter
    (fun bytes ->
      let _, text = I8080_core.Instr.describe bytes ~origin:t.start in
      print_endline (Option.get text))
    [ [ 0x3e; 0x2a ]; [ 0x32; 0x00; 0x76 ]; [ 0xc9 ] ];
  let loop = Loop.create ~adaptive:false ~now_ms:(fun () -> 0.) () in
  let sha256 = Loop.load loop ~image ~entry:t.start in
  let batch = Loop.round loop in
  Printf.printf "%d clocks, %d frame\n" batch.clocks (Loop.frames loop);
  let cells = Option.get (Loop.cells loop) in
  Stub.show cells;
  let line = Rk86_web_core.Cells_log.line (Loop.cycle loop) cells in
  print_endline line;
  check "the frame read back" (Rk86_web_core.Cells_log.parse line = Ok [ (Loop.cycle loop, cells) ]);
  messages ~clock:(Loop.cycle loop) cells;
  let bundle =
    ok
      (Bundle.make
         (ok (Session.parse (Session.print (Loop.session loop))))
         ~images:(Loop.images loop))
  in
  List.iter
    (fun (l : Session.line) -> Printf.printf "@%s %s\n" (Clock.to_string l.cycle) (action l.action))
    (Bundle.session bundle).lines;
  check "the bundled image" (Bundle.resolve bundle ~sha256 = image);
  let archive = Rk86_web_core.Tar.write (Bundle.entries bundle) in
  Printf.printf "archive of %d bytes, sha256 %s\n" (String.length archive) (Session.digest archive);
  let files = ok (Rk86_web_core.Tar.read archive) in
  let again = ok (Bundle.load (fun name -> Ok (List.assoc_opt name files))) in
  check "the archived image" (Bundle.resolve again ~sha256 = image);
  Loop.close loop;
  Fixtures.run ()
