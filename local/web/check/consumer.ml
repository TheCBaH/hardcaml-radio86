module Clock = Rk86_clock
module Samples = Rk86_stream.Samples
module Tape = Rk86_spec.Tape
module Session = Rk86_session.Session
module Bundle = Rk86_session.Bundle
module Cells = Rk86_console_core.Cells
module Glyphs = Rk86_console_core.Glyphs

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

(* a frame of the CRTC: a character on every scan line of every cell, then its end *)
module Screen = struct
  let text = [| "PURE"; "8080" |]
  let lines = 3
  let columns = String.length text.(0)

  let scans =
    List.init
      (Array.length text * lines * columns)
      (fun i ->
        let row = i / (lines * columns)
        and line = i / columns mod lines
        and column = i mod columns in
        [
          ("scan", 1);
          ("scan_row", row);
          ("scan_line", line);
          ("scan_column", column);
          ("scan_char", Char.code text.(row).[column]);
        ])

  let records (h : Samples.header) =
    List.mapi
      (fun cycle set ->
        let value (name, _) = Option.value (List.assoc_opt name set) ~default:0 in
        {
          Samples.cycle = Clock.of_int cycle;
          tags = 0;
          fetch = None;
          values = Array.of_list (List.map value h.roles);
        })
      (scans @ [ [ ("frame", 1) ] ])
end

module Engine = struct
  type t = {
    header : Samples.header;
    writer : Samples.Writer.t;
    mutable cycle : Clock.t;
    mutable script : Samples.record list;
  }

  let create ~tier ?(watch = []) ?images:_ ~image:_ () =
    let header = Samples.header ~tier ~watch in
    {
      header;
      writer = Samples.Writer.create header;
      cycle = Clock.zero;
      script = Screen.records header;
    }

  let header t = t.header
  let header_bytes t = Samples.Writer.header t.writer
  let apply _ _ = ()

  let run t ~clocks ?stop:_ () =
    let end_ = Clock.add_int t.cycle clocks in
    let now, later =
      List.partition (fun (r : Samples.record) -> Clock.O.(r.cycle < end_)) t.script
    in
    List.iter (Samples.Writer.record t.writer) now;
    t.script <- later;
    t.cycle <- end_;
    Samples.Writer.finish t.writer ~end_

  let cycle t = t.cycle
  let ram _ = None
  let close _ = ()
end

module Loop = Rk86_console_core.Loop.Make (Engine)

let show (c : Cells.t) =
  for row = 0 to c.rows - 1 do
    let cell column = Glyphs.of_code (Cells.cell c ~row ~column).code in
    print_endline ("|" ^ String.concat "" (List.init c.columns cell) ^ "|")
  done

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

let run () =
  clocks ();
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
  show (Option.get (Loop.cells loop));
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
  Loop.close loop;
  Fixtures.run ()
