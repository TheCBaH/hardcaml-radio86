module Events = Rk86_observe.Events
module Raster = Rk86_observe.Raster

type cell = { code : int option; blank : bool; reverse : bool; underline : bool; highlight : bool }
type t = { rows : int; columns : int; cells : cell array; cursor : (int * int) option }

let contributing ~lines =
  if lines >= 3 then List.init (lines - 2) (fun i -> i + 1) else List.init lines Fun.id

let cell t ~row ~column = t.cells.((row * t.columns) + column)

let of_frame (f : Raster.frame) =
  if not f.complete then None
  else
    let scans ~row ~column lines =
      List.filter_map (fun line -> Raster.scan f ~row ~line ~column) lines
    in
    let on get l = List.length (List.filter (fun s -> get s = Some true) l) in
    let all_lines = List.init f.lines Fun.id and inner = contributing ~lines:f.lines in
    let cursor = ref None in
    let cells =
      Array.init (f.rows * f.columns) (fun i ->
          let row = i / f.columns and column = i mod f.columns in
          let every = scans ~row ~column all_lines and decisive = scans ~row ~column inner in
          let n = List.length decisive in
          if !cursor = None && on (fun (s : Events.scan) -> s.cursor) every > 0 then
            cursor := Some (row, column);
          {
            code = List.find_map (fun (s : Events.scan) -> s.char) every;
            blank = n > 0 && on (fun (s : Events.scan) -> s.vsp) decisive = n;
            reverse = 2 * on (fun (s : Events.scan) -> s.rvv) decisive > n;
            underline = on (fun (s : Events.scan) -> s.lten) every > 0;
            highlight = on (fun (s : Events.scan) -> s.hlgt) every > 0;
          })
    in
    Some { rows = f.rows; columns = f.columns; cells; cursor = !cursor }
