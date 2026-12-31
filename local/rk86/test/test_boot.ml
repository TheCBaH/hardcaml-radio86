(* The monitor booting on the machine. Nothing printed holds ROM bytes: addresses, counts, device
   writes and verdicts only; its screen goes to out/rk86/private. *)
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

let fetch = Rk86.Scenario.fetch

let%expect_test "frame_withheld" =
  let t = Sim.create ~frame_interrupt:false () in
  let seen = Hashtbl.create 64 and polls = ref 0 and dma = ref 0 in
  clocks t 1_000_000 ~each:(fun t ->
      (match fetch t with Some 0xfae1 -> incr polls | _ -> ());
      (match fetch t with Some a when !polls > 0 -> Hashtbl.replace seen a () | _ -> ());
      match commit t with Some c when c.write && c.addr >= 0xe000 -> incr dma | _ -> ());
  Printf.printf "polls over a thousand: %b\n" (!polls > 1000);
  Printf.printf "fetched since the first: %s\n"
    (String.concat " "
       (List.map (Printf.sprintf "%04x")
          (List.sort compare (List.of_seq (Hashtbl.to_seq_keys seen)))));
  Printf.printf "writes to the DMA: %d\n" !dma;
  [%expect
    {|
    polls over a thousand: true
    fetched since the first: fae1 fae2 fae4
    writes to the DMA: 0
    |}]

(* the first read has DU beside IR: the CRTC asked for a row before the monitor programmed the DMA *)
let%expect_test "status_read_ready_grant" =
  let scenario = Rk86.Scenario.status_read_ready_grant in
  let ram = scenario.ram in
  let t, capture = observed ~rom:monitor ~ram (fun t -> scenario.drive t) in
  let events = capture.events in
  let status = Rk86.Scenario.status in
  (* the commits of status reads, and those of the second master *)
  let reads =
    List.filter_map
      (function
        | Rk86_observe.Events.Bus (Commits.Commit c)
          when c.addr = Some status && c.write = Some false ->
            Some c
        | _ -> None)
      events
  in
  List.iter
    (fun (c : Commits.commit) -> Printf.printf "status read commit: %02x\n" (Option.get c.data))
    reads;
  (* the same reads as the core's bus model decodes them from the pins *)
  List.iter
    (function
      | Rk86_observe.Events.Cpu { ev = I8080_trace.Events.Bus (Done x); _ }
        when x.addr = Some status && x.kind = I8080_trace.Bus.Mem_read ->
          Printf.printf "decoded read: %02x, over a thousand waits %b\n" (Option.get x.data)
            (x.waits > 1000)
      | _ -> ())
    events;
  (* the core's accumulator at the first fetch after the stalled read *)
  let stalled = List.hd reads in
  let after =
    List.find
      (fun (cycle, (f : I8080_trace.Frame.t)) ->
        cycle > stalled.cycle && f.sync = Some true && f.dout = Some 0xa2)
      capture.frames
  in
  Printf.printf "A after it: %02x\n" (Option.get (Option.get (snd after).regs).acc);
  let held =
    List.filter
      (fun (cycle, _) -> cycle > stalled.cycle && cycle <= Rk86_clock.add_int stalled.cycle 36)
      capture.frames
  in
  Printf.printf "HLDA in the four T-states after the commit: %b\n"
    (List.for_all (fun (_, (f : I8080_trace.Frame.t)) -> f.hlda = Some true) held);
  List.iter
    (function
      | Rk86_observe.Events.Bus (Commits.Commit c) when c.owner = Some Commits.Dma ->
          Printf.printf "second master, %d clocks after: %s %04x %02x\n"
            (Rk86_clock.diff c.cycle stalled.cycle)
            (if c.write = Some true then "w" else "r")
            (Option.get c.addr) (Option.get c.data)
      | _ -> ())
    events;
  Printf.printf "[2001] %02x, replayed %02x\n" (Sim.ram_byte t 0x2001)
    (replayed ~ram capture 0x2001);
  [%expect
    {|
    status read commit: 66
    status read commit: 44
    decoded read: 66, over a thousand waits true
    decoded read: 44, over a thousand waits false
    A after it: 66
    HLDA in the four T-states after the commit: true
    second master, 3 clocks after: r 2000 a7
    second master, 5 clocks after: w 2001 5a
    [2001] 5a, replayed 5a
    |}]

let compare_writes what expected got =
  let rec go k = function
    | [], [] -> Printf.printf "%s: %d writes as listed\n" what k
    | e :: es, g :: gs when e = g -> go (k + 1) (es, gs)
    | es, gs ->
        let first = function [] -> "none" | x :: _ -> x in
        Printf.printf "%s: write %d is %s, listed %s\n" what k (first gs) (first es)
  in
  go 0 (expected, got)

let address name = Option.get (Rk86_observe.Labels.address name)

let%expect_test "boot_to_prompt" =
  let fetches = Hashtbl.create 1024 and order = ref [] in
  let count a = Option.value (Hashtbl.find_opt fetches a) ~default:0 in
  let getc = address "ENTRY_GETC" and prompt = address "PROMPT_LOOP" in
  let writes = ref [] and turns = ref [] and flagged = ref 0 in
  let t = Sim.create () in
  Rk86.Scenario.boot t ~each:(fun t ->
      Option.iter
        (fun a ->
          Hashtbl.replace fetches a (count a + 1);
          if a = prompt then order := Printf.sprintf "prompt at @%d" (t.cycles - 1) :: !order;
          if a = getc then begin
            if count a = 1 then
              order := Printf.sprintf "first entry_getc at @%d" (t.cycles - 1) :: !order;
            turns := List.rev !writes :: !turns;
            writes := []
          end)
        (fetch t);
      if get t.o.unsupported <> 0 then incr flagged;
      match commit t with
      | Some c when c.write && c.addr >= 0x8000 ->
          writes := Printf.sprintf "%04x %02x" c.addr c.data :: !writes
      | _ -> ());
  List.iter print_endline (List.rev !order);
  (* the poll of the frame flag is mov, ani and jz: six bytes *)
  let poll = address "WAIT_FRAME_START" in
  Printf.printf "polls of the frame flag left: %d\n" (count (poll + 6));
  List.iter
    (fun name ->
      let a = address name in
      Printf.printf "%s (%04x) fetched %d times\n" (String.lowercase_ascii name) a (count a))
    [ "PROMPT_LOOP"; "ENTRY_GETC"; "ENTRY_SCAN_KBD"; "FAST_KBD_CONTRL"; "PROCESS_RUSLAT" ];
  let boot, pass = expected_writes () in
  (match List.rev !turns with
  | first :: rest ->
      compare_writes "boot" boot first;
      List.iteri (fun k w -> compare_writes (Printf.sprintf "pass %d" (k + 1)) pass w) rest
  | [] -> print_endline "entry_getc never fetched");
  Printf.printf "accesses flagged unsupported: %d\n" !flagged;
  [%expect
    {|
    prompt at @1902090
    first entry_getc at @1957449
    polls of the frame flag left: 2
    prompt_loop (f86c) fetched 1 times
    entry_getc (fe63) fetched 5 times
    entry_scan_kbd (fe72) fetched 20 times
    fast_kbd_contrl (fe7d) fetched 20 times
    process_ruslat (fe51) fetched 0 times
    boot: 123 writes as listed
    pass 1: 3 writes as listed
    pass 2: 3 writes as listed
    pass 3: 3 writes as listed
    pass 4: 3 writes as listed
    accesses flagged unsupported: 0
    |}]

(* a position of a displayed field: what the scan showed on each of its lines, and its dots *)
type position = { char : int; vsp : bool; cursor : bool; mutable dots : int }

let rows = 30
let lines = 10
let columns = 78

type field = { number : int; positions : position array (* by row, line and column *) }

let index row line column = (((row * lines) + line) * columns) + column

(* collects the displayed fields of a run; the dots of a position come out during the character clock
   after the one that leaves it *)
let recorder () =
  let blank = { char = -1; vsp = true; cursor = false; dots = -1 } in
  let fresh () = Array.make (rows * lines * columns) blank in
  let current = ref (fresh ()) and ended = ref [] in
  let leaving = ref None and taken = ref 0 and bits = ref 0 in
  let each (t : Sim.t) =
    let v = t.o.video and s = t.o.scan in
    if get v.dot_ce = 1 && get v.active = 1 then begin
      bits := (!bits lsl 1) lor get v.dot;
      incr taken;
      match !leaving with Some p when !taken = Rk86.Glyph.width -> p.dots <- !bits | _ -> ()
    end;
    if get s.strobe = 1 then begin
      let p = { char = get s.char; vsp = get s.vsp = 1; cursor = get s.cursor = 1; dots = -1 } in
      !current.(index (get s.row) (get s.line) (get s.column)) <- p;
      leaving := Some p;
      taken := 0;
      bits := 0
    end;
    if get t.o.obs_frame = 1 then begin
      ended := { number = get s.field; positions = !current } :: !ended;
      current := fresh ()
    end
  in
  (each, fun () -> !ended)

(* a row's codes as its second line shows them, printable *)
let row_text code row =
  String.init columns (fun column ->
      match code row column with 0 -> ' ' | c when c >= 0x20 && c < 0x7f -> Char.chr c | _ -> '?')

(* out/rk86/private of the source tree, which no upload takes *)
let private_directory name =
  let root =
    match Sys.getenv_opt "INSIDE_DUNE" with
    | Some build -> Filename.dirname (Filename.dirname build)
    | None -> failwith "private_directory: not under dune"
  in
  List.fold_left
    (fun dir part ->
      let dir = Filename.concat dir part in
      if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
      dir)
    root
    [ "out"; "rk86"; "private"; name ]

let write_lines dir name l =
  Out_channel.with_open_bin (Filename.concat dir name) (fun oc ->
      List.iter (fun s -> output_string oc (s ^ "\n")) l)

(* The two settled frames, from the CRTC's scanout: blank but for the monitor's banner at the top of
   its text area, row 3 and column 8, and the prompt below it, with the cursor after the prompt. The
   dots are those Glyph.render gives for these codes with the monitor's CRTC parameters. *)
let%expect_test "boot_banner" =
  (* a string of the monitor, [skip] bytes of control codes after its label, up to its NUL *)
  let string label skip =
    let at = (address label land 0x7ff) + skip in
    String.sub monitor at (String.index_from monitor at '\000' - at)
  in
  let banner = string "RADIO_PROMPT" 1 and prompt = string "PROMPT" 2 in
  let top = 3 and left = 8 in
  let code row column =
    let text = if row = top then banner else if row = top + 1 then prompt else "" in
    let k = column - left in
    if k >= 0 && k < String.length text then Char.code text.[k] else 0
  in
  let each, ended = recorder () in
  Rk86.Scenario.settle ~each (Sim.create ());
  let frames =
    match ended () with
    | second :: first :: _ -> [ first; second ]
    | _ -> failwith "boot_banner: fewer than two fields"
  in
  let params = (0x4d, 0x1d, 0x99, 0x93) in
  let right f row =
    let at line column =
      let p = f.positions.(index row line column) in
      let cursor = row = top + 1 && column = left + String.length prompt && f.number land 8 = 0 in
      let code = code row column in
      p.char = code
      && p.vsp = (line = 0 || line = lines - 1)
      && p.cursor = cursor
      && p.dots = (Rk86.Glyph.render ~cursor ~params code).(line)
    in
    List.for_all
      (fun line -> List.for_all (at line) (List.init columns Fun.id))
      (List.init lines Fun.id)
  in
  let dir = private_directory "boot_banner" in
  let all_rows = List.init rows Fun.id in
  let shown f row column = f.positions.(index row 1 column).char in
  let wrong =
    List.concat
      (List.mapi
         (fun k f ->
           write_lines dir
             (Printf.sprintf "frame%d.txt" (k + 1))
             (List.map (row_text (shown f)) all_rows);
           List.filter_map (fun r -> if right f r then None else Some (k + 1, r)) all_rows
           |> List.map (fun (k, r) -> (k, r, row_text (shown f) r)))
         frames)
  in
  write_lines dir "diff.txt"
    (List.map
       (fun (k, r, got) ->
         Printf.sprintf "frame %d row %d: |%s| expected |%s|" k r got (row_text code r))
       wrong);
  (match wrong with
  | [] -> print_endline "boot_banner: ok"
  | (_, row, _) :: _ -> Printf.printf "boot_banner: row %d\n" row);
  [%expect {| boot_banner: ok |}]
