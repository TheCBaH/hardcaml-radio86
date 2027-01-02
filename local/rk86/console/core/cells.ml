module Events = Rk86_stream.Events
module Raster = Rk86_stream.Raster

type cell = { code : int option; blank : bool; reverse : bool; underline : bool; highlight : bool }
type t = { rows : int; columns : int; cells : cell array; cursor : (int * int) option }

let contributing ~lines =
  if lines >= 3 then List.init (lines - 2) (fun i -> i + 1) else List.init lines Fun.id

let cell t ~row ~column = t.cells.((row * t.columns) + column)
let is_on = function Some true -> true | _ -> false

let of_frame (f : Raster.frame) =
  if not f.complete then None
  else
    let cursor = ref None in
    let cells =
      Array.init (f.rows * f.columns) (fun i ->
          let row = i / f.columns and column = i mod f.columns in
          let code = ref None and underline = ref false and highlight = ref false in
          let here = ref false in
          (* of the lines of [contributing] *)
          let n = ref 0 and dark = ref 0 and inverse = ref 0 in
          for line = 0 to f.lines - 1 do
            match Raster.scan f ~row ~line ~column with
            | None -> ()
            | Some s ->
                (match !code with None -> code := s.char | Some _ -> ());
                if is_on s.lten then underline := true;
                if is_on s.hlgt then highlight := true;
                if is_on s.cursor then here := true;
                if f.lines < 3 || (line > 0 && line < f.lines - 1) then begin
                  incr n;
                  if is_on s.vsp then incr dark;
                  if is_on s.rvv then incr inverse
                end
          done;
          (match !cursor with None when !here -> cursor := Some (row, column) | _ -> ());
          {
            code = !code;
            blank = !n > 0 && !dark = !n;
            reverse = 2 * !inverse > !n;
            underline = !underline;
            highlight = !highlight;
          })
    in
    Some { rows = f.rows; columns = f.columns; cells; cursor = !cursor }
