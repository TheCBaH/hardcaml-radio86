(* The RTL's run of a case, for comparison with MAME's (rk86_observe compare): the events of the run
   in the lines of {!Mame.events}, the RAM at the case's checkpoint, and the fields the CRTC showed:
   the selected one and the one before it, as the codes of their cells. A run holds ROM bytes and
   screens: keep what it writes private. *)

type t = {
  lines : string list;
  ram : string;  (** at the checkpoint *)
  selected : int array;  (** the codes of the cells, row by row; -1 where none was scanned *)
  previous : int array;
}

type field = { number : int; codes : int array; mutable odd : int }

let fresh number = { number; codes = Array.make (Grid.columns * Grid.rows) (-1); odd = 0 }

let run (c : Case.t) =
  let lines = ref [] and ram = ref "" in
  let note l = lines := l :: !lines in
  let current = ref (fresh (-1)) and before = ref (fresh (-1)) in
  let scan (t : Sim.t) =
    if Sim.get t.o.scan.strobe = 1 && Sim.get t.o.scan.line = 1 then begin
      let s = t.o.scan in
      let field = Sim.get s.field in
      if field <> !current.number then begin
        before := !current;
        current := fresh field
      end;
      let row = Sim.get s.row and column = Sim.get s.column in
      if row < Grid.rows && column < Grid.columns then begin
        let k = (row * Grid.columns) + column in
        !current.codes.(k) <- Sim.get s.char;
        let cursor_here = Sim.get s.cursor = 1 in
        (* a field attribute, or any of reverse, highlight and underline off the cursor *)
        if
          Sim.get s.attr <> 0
          || Sim.get s.hlgt = 1
          || ((Sim.get s.rvv = 1 || Sim.get s.lten = 1) && not cursor_here)
        then !current.odd <- !current.odd + 1
      end
    end
  in
  let t = Sim.create ~ram:(Case.image c) () in
  let on_checkpoint (t : Sim.t) =
    ram := String.init Ram.words (fun a -> Char.chr (Sim.ram_byte t a))
  in
  Scenario.drive_case c ~each:scan ~note ~on_checkpoint t;
  note (Printf.sprintf "odd %d" !current.odd);
  { lines = List.rev !lines; ram = !ram; selected = !current.codes; previous = !before.codes }

(** The files of a run, [<case>.rtl.{lines,ram,sel,prev}] in [dir]: only the lines hold no ROM bytes. *)
let write ~dir ~name t =
  let file ext = Filename.concat dir (name ^ ".rtl." ^ ext) in
  let out ext s = Out_channel.with_open_bin (file ext) (fun oc -> output_string oc s) in
  out "lines" (String.concat "\n" t.lines ^ "\n");
  out "ram" t.ram;
  out "sel" (Grid.to_string t.selected);
  out "prev" (Grid.to_string t.previous)
