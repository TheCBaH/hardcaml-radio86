(* A scripted engine that draws one frame: what the console's loop runs here. *)

module Clock = Rk86_clock
module Samples = Rk86_stream.Samples
module Cells = Rk86_console_core.Cells
module Glyphs = Rk86_console_core.Glyphs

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
    mutable header : Samples.header;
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

  let set_tier t tier =
    t.header <- Samples.header ~tier ~watch:t.header.watch;
    Samples.Writer.set_header t.writer t.header

  let run t ~clocks ?stop:_ () =
    let end_ = Clock.add_int t.cycle clocks in
    let now, later =
      List.partition (fun (r : Samples.record) -> Clock.O.(r.cycle < end_)) t.script
    in
    List.iter (Samples.Writer.record t.writer) now;
    t.script <- later;
    t.cycle <- end_;
    Samples.Writer.finish t.writer ~end_

  let hits _ = Rk86_session.Stop.none
  let set_break _ _ _ = ()
  let cycle t = t.cycle
  let ram _ = None
  let rom _ = None
  let shadowed _ = None
  let close _ = ()
end

let show (c : Cells.t) =
  for row = 0 to c.rows - 1 do
    let cell column = Glyphs.of_code (Cells.cell c ~row ~column).code in
    print_endline ("|" ^ String.concat "" (List.init c.columns cell) ^ "|")
  done
