(* The RTL's run of a case, for comparison with MAME's (rk86_observe compare): the events of the run
   in the lines of {!Mame.events}, the RAM at the case's checkpoint, and the fields the CRTC showed:
   the selected one and the one before it, as the codes of their cells. A game case ({!Case.t}'s
   [response]) is {!Game}'s sequence instead: the lines of {!Game}, the RAM and the grid at each of
   its two snapshots, and for each grid the cells' reverse video. A run holds ROM bytes and screens:
   keep what it writes private. *)

type t = {
  lines : string list;
  ram : string;  (** at the checkpoint *)
  selected : int array;  (** the codes of the cells, row by row; -1 where none was scanned *)
  previous : int array;
  extra : (string * string) list;
      (** more files, by extension: a game's second snapshot and grids *)
}

(* the reverse grid's values: the cell is shown reversed, or not, or has the cursor, which is
   compared by its glyph alone *)
let normal = 0
let reversed = 1
let with_cursor = 2

type field = {
  number : int;
  codes : int array;
  mutable odd : int;
  rvv : int array;  (** scan lines of the cell with RVV *)
  seen : int array;  (** the lines that contribute to the glyph *)
  cursor : bool array;
  underline : bool array;
  highlight : bool array;
  attribute : bool array;
}

let cells = Grid.columns * Grid.rows

let fresh number =
  {
    number;
    codes = Array.make cells (-1);
    odd = 0;
    rvv = Array.make cells 0;
    seen = Array.make cells 0;
    cursor = Array.make cells false;
    underline = Array.make cells false;
    highlight = Array.make cells false;
    attribute = Array.make cells false;
  }

(* the lines of a cell that give its glyph: all but the first and the last, which the CRTC blanks (the
   interior; every one in a cell of two lines or fewer) *)
let contributes ~lines line = lines <= 2 || (line >= 1 && line <= lines - 2)

(** The reverse video of each cell: on the majority of its contributing lines; the cursor's cell apart. *)
let reverse f =
  Array.init cells (fun k ->
      if f.cursor.(k) then with_cursor
      else if f.seen.(k) > 0 && 2 * f.rvv.(k) > f.seen.(k) then reversed
      else normal)

(** The counts of cells of a field with each attribute the comparison ignores or tells apart. *)
let counts f =
  let n a = Array.fold_left (fun n v -> if v then n + 1 else n) 0 a in
  let reverse = Array.fold_left (fun n v -> if v = reversed then n + 1 else n) 0 (reverse f) in
  [
    ("reverse", reverse);
    ("underline", n f.underline);
    ("highlight", n f.highlight);
    ("field_attribute", n f.attribute);
  ]

let lines_per_row = (fun (_, _, p3, _) -> (p3 land 0xf) + 1) Mame.params

(* The scan of the CRTC, field by field: the current field and the one before it. A field becomes the
   current one at its first code (row 0, line 1), the scan lines before it being its own. *)
let scanner () =
  let current = ref (fresh (-1)) and before = ref (fresh (-1)) and next = ref None in
  let scan (t : Sim.t) =
    if Sim.get t.o.scan.strobe = 1 then begin
      let s = t.o.scan in
      let field = Sim.get s.field in
      let f =
        if field = !current.number then !current
        else
          match !next with
          | Some n when n.number = field -> n
          | _ ->
              let n = fresh field in
              next := Some n;
              n
      in
      let row = Sim.get s.row and column = Sim.get s.column and line = Sim.get s.line in
      if line = 1 && f != !current then begin
        before := !current;
        current := f;
        next := None
      end;
      if row < Grid.rows && column < Grid.columns then begin
        let k = (row * Grid.columns) + column in
        let cursor_here = Sim.get s.cursor = 1 in
        if line = 1 then begin
          f.codes.(k) <- Sim.get s.char;
          (* a field attribute, or any of reverse, highlight and underline off the cursor *)
          if
            Sim.get s.attr <> 0
            || Sim.get s.hlgt = 1
            || ((Sim.get s.rvv = 1 || Sim.get s.lten = 1) && not cursor_here)
          then f.odd <- f.odd + 1
        end;
        if contributes ~lines:lines_per_row line then begin
          f.seen.(k) <- f.seen.(k) + 1;
          if Sim.get s.rvv = 1 then f.rvv.(k) <- f.rvv.(k) + 1
        end;
        if cursor_here then f.cursor.(k) <- true;
        if Sim.get s.lten = 1 && not cursor_here then f.underline.(k) <- true;
        if Sim.get s.hlgt = 1 then f.highlight.(k) <- true;
        if Sim.get s.attr <> 0 then f.attribute.(k) <- true
      end
    end
  in
  (scan, (fun () -> !current), fun () -> !before)

let run_monitor (c : Case.t) =
  let lines = ref [] and ram = ref "" in
  let note l = lines := l :: !lines in
  let scan, current, before = scanner () in
  let t = Sim.create ~ram:(Case.image c) () in
  let on_checkpoint (t : Sim.t) =
    ram := String.init Ram.words (fun a -> Char.chr (Sim.ram_byte t a))
  in
  Scenario.drive_case c ~each:scan ~note ~on_checkpoint t;
  note (Printf.sprintf "odd %d" (current ()).odd);
  {
    lines = List.rev !lines;
    ram = !ram;
    selected = (current ()).codes;
    previous = (before ()).codes;
    extra = [];
  }

(* the keyboard inputs of the stimulus lines "<cycle> <port> <hex>": the keys held from each clock *)
let inputs_of_stimulus () =
  let keys = ref 0L and mods = ref 0 and log = ref [] in
  let names () =
    let down = ref [] in
    Array.iteri
      (fun line row ->
        Array.iteri
          (fun r name ->
            if Int64.logand !keys (Int64.shift_left 1L ((8 * line) + r)) <> 0L then
              down := name :: !down)
          row)
      Keyboard.matrix;
    Array.iteri
      (fun m name -> if !mods land (1 lsl m) <> 0 then down := name :: !down)
      Keyboard.modifiers;
    List.sort compare !down
  in
  let emit line =
    match String.split_on_char ' ' line with
    | [ cycle; port; hex ] when port = "keys" || port = "modifiers" -> (
        match (int_of_string_opt cycle, Int64.of_string_opt ("0x" ^ hex)) with
        | Some at, Some v -> (
            if port = "keys" then keys := v else mods := Int64.to_int v;
            let held = names () in
            (* both ports change in one clock: the later line replaces the state of that clock *)
            log :=
              match !log with
              | { Game.at = a; _ } :: rest when a = at -> { Game.at; held } :: rest
              | l -> { Game.at; held } :: l)
        | _ -> ())
    | _ -> ()
  in
  (emit, fun () -> List.rev !log)

let to_ram (t : Sim.t) = String.init Ram.words (fun a -> Char.chr (Sim.ram_byte t a))

let run_game (c : Case.t) =
  let lines = ref [] in
  let note l = lines := l :: !lines in
  let scan, current, _ = scanner () in
  let emit, inputs = inputs_of_stimulus () in
  let t = Sim.create ~ram:(Case.image c) ~stimulus:emit () in
  let ram_a = ref "" and ram_b = ref "" in
  let grids = ref [] and counts_a = ref [] in
  let snapshot which t = match which with `A -> ram_a := to_ram t | `B -> ram_b := to_ram t in
  let grid which field =
    let f = current () in
    if f.number <> field then failwith "Capture: the field that ended is not the one scanned";
    grids := (which, (Array.copy f.codes, reverse f)) :: !grids;
    if which = `A then counts_a := counts f
  in
  let game = Scenario.drive_game c ~inputs ~each:scan ~note ~snapshot ~grid t in
  List.iter note (Game.lines game);
  List.iter (fun (n, v) -> note (Printf.sprintf "gcount %s %d" n v)) !counts_a;
  let codes which =
    Option.fold ~none:""
      ~some:(fun (codes, _) -> Grid.to_string codes)
      (List.assoc_opt which !grids)
  in
  let rev which =
    Option.fold ~none:"" ~some:(fun (_, rev) -> Grid.to_string rev) (List.assoc_opt which !grids)
  in
  let a = List.assoc_opt `A !grids in
  {
    lines = List.rev !lines;
    ram = !ram_a;
    selected = (match a with Some (codes, _) -> codes | None -> Array.make cells (-1));
    previous = Array.make cells (-1);
    extra =
      [
        ("response.ram", !ram_b);
        ("rev", rev `A);
        ("response.sel", codes `B);
        ("response.rev", rev `B);
      ];
  }

let run (c : Case.t) = if c.response <> None then run_game c else run_monitor c

(** The files of a run, [<case>.rtl.{lines,ram,sel,prev}] in [dir] and those of a game's: only the lines
    hold no ROM bytes. *)
let write ~dir ~name t =
  let file ext = Filename.concat dir (name ^ ".rtl." ^ ext) in
  let out ext s = Out_channel.with_open_bin (file ext) (fun oc -> output_string oc s) in
  out "lines" (String.concat "\n" t.lines ^ "\n");
  out "ram" t.ram;
  out "sel" (Grid.to_string t.selected);
  out "prev" (Grid.to_string t.previous);
  List.iter (fun (ext, s) -> out ext s) t.extra
