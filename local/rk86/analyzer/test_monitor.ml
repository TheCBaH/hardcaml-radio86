(* The monitor model on the run of {!Go_break}. Printed: its phases, symbols, addresses, cycle counts
   and what was typed; the screen stays private. *)
module Monitor = Rk86_observe.Monitor
module Raster = Rk86_observe.Raster
module Keyboard_model = Rk86_observe.Keyboard_model
module Render = Rk86_observe.Render
open Go_break

let print o = List.iter print_endline (Render.to_text (Monitor o))

(* the routines no other routine was open around, each with how often *)
let outermost l =
  List.fold_left
    (fun seen -> function
      | Monitor.Routine { depth = 0; name; _ } -> (
          match List.assoc_opt name seen with
          | Some n -> (name, n + 1) :: List.remove_assoc name seen
          | None -> (name, 1) :: seen)
      | _ -> seen)
    [] l
  |> List.sort compare
  |> List.map (fun (name, n) -> Printf.sprintf "%s %d" name n)
  |> String.concat ", "

let cell addr =
  let k = addr - Rk86_observe.Vram.base in
  Printf.sprintf "row %d column %d" (k / 78) (k mod 78)

let%expect_test "monitor_phases_boot" =
  let boot, _ = boot_and_after () in
  List.iter (function Monitor.Phase _ as o -> print o | _ -> ()) boot;
  Printf.printf "routines: %s\n" (outermost boot);
  Printf.printf "deepest: %d\n"
    (List.fold_left (fun m -> function Monitor.Routine r -> max m r.depth | _ -> m) 0 boot);
  let cursor =
    List.fold_left (fun c -> function Monitor.Cursor x -> Some x.addr | _ -> c) None boot
  in
  Printf.printf "cursor at %s\n" (cell (Option.get (Option.get cursor)));
  List.iter (function Monitor.Ruslat _ as o -> print o | _ -> ()) boot;
  [%expect
    {|
    @111 monitor: boot
    @1902090 monitor: prompt
    @1957143 monitor: line input
    routines: CMD_F 1, ENTRY_PUTS 2, ENTRY_VIDEO 2
    deepest: 3
    cursor at row 4 column 11
    @308109 ruslat lat
    |}]

let%expect_test "monitor_breakpoint" =
  let r = Lazy.force run in
  let _, after = boot_and_after () in
  List.iter (function Monitor.Routine _ | Cursor _ -> () | o -> print o) after;
  (* what the monitor does between the breakpoint and the prompt *)
  let rec from_return = function
    | Monitor.Phase { phase = Breakpoint_return _; _ } :: rest -> until_prompt [] rest
    | _ :: rest -> from_return rest
    | [] -> []
  and until_prompt found = function
    | Monitor.Phase { phase = Prompt; _ } :: _ -> List.rev found
    | o :: rest -> until_prompt (o :: found) rest
    | [] -> []
  in
  Printf.printf "routines of the return: %s\n" (outermost (from_return after));
  let case = Go_break.case in
  let has p = List.exists (function Monitor.Phase { phase; _ } -> p phase | _ -> false) after in
  Printf.printf "entered at the case's entry %b, returned from its breakpoint %b\n"
    (has (fun p -> p = User (Option.get case.entry)))
    (has (fun p -> p = Breakpoint_return case.breakpoint));
  List.iter
    (fun (addr, bytes) ->
      let held = List.init (String.length bytes) (fun k -> Monitor.byte r.memory (addr + k)) in
      Printf.printf "%04x, %d bytes: as the case expects %b\n" addr (String.length bytes)
        (held = List.init (String.length bytes) (fun k -> Some (Char.code bytes.[k]))))
    Go_break.case.expect;
  let last = Option.get r.last in
  Printf.printf "%d fields, rows unlike their feed %d\n" r.fields r.mismatched;
  Printf.printf "the last field shows the video RAM: %b, complete %b\n" (last.differs = 0)
    last.frame.complete;
  let (row, column), at = Option.get r.cursor in
  Printf.printf "the last cursor shown, %d,%d, is the monitor's: %b\n" row column
    (at = Some (Rk86_observe.Vram.base + (row * 78) + column));
  [%expect
    {|
    @10490439 line "G1,6" ended by enter
    @10490439 monitor: parse
    @10511499 monitor: command G
    @10511499 command G 0001 0006 0000, second typed
    @10512480 breakpoint at 0006 over 3e
    @10513722 monitor: user program 0001
    @10514001 monitor: breakpoint return from 0006
    @10813953 breakpoint at 0006 gets 3e, its byte
    @10814052 monitor: prompt
    @10866261 monitor: line input
    routines of the return: 0030 1, CMP_HL_DE 1, PRINT_ADDR_FROM_HL 1
    entered at the case's entry true, returned from its breakpoint true
    0001, 13 bytes: as the case expects true
    0010, 2 bytes: as the case expects true
    7614, 2 bytes: as the case expects true
    35 fields, rows unlike their feed 0
    the last field shows the video RAM: true, complete true
    the last cursor shown, 6,11, is the monitor's: true
    |}]

let%expect_test "keyboard_model_seen_keys" =
  let r = Lazy.force run in
  Printf.printf "table and modifiers are the machine's: %b\n"
    (Keyboard_model.matrix = Rk86.Keyboard.matrix
    && Keyboard_model.modifiers = Rk86.Keyboard.modifiers);
  let ups =
    List.filter_map
      (function
        | Keyboard_model.Up { cycle; key; since; reads } -> Some (cycle, key, since, reads)
        | _ -> None)
      r.keys
  in
  let typed = Go_break.case.keys in
  Printf.printf "typed: %s\n"
    (String.concat " " (List.map (fun (k : Rk86.Case.key) -> k.name) typed));
  Printf.printf "seen:  %s\n" (String.concat " " (List.map (fun (_, key, _, _) -> key) ups));
  List.iter2
    (fun (cycle, key, since, reads) (k : Rk86.Case.key) ->
      Printf.printf "%s down %d ms of %d, found by %d reads\n" key
        (Rk86_clock.diff cycle since / 16000)
        ((match k.hold with Clocks n -> n | Stamp _ -> 0) * 9 / 16000)
        reads)
    ups typed;
  List.iter
    (function
      | Keyboard_model.Scans _ as o -> print_endline (List.hd (Render.to_text (Keyboard o)))
      | _ -> ())
    r.keys;
  Printf.printf "bus violations: %d\n" r.violations;
  [%expect
    {|
    table and modifiers are the machine's: true
    typed: G 1 , 6 enter
    seen:  G 1 , 6 enter
    G down 69 ms of 69, found by 1122 reads
    1 down 69 ms of 69, found by 990 reads
    , down 69 ms of 69, found by 1043 reads
    6 down 69 ms of 69, found by 1027 reads
    enter down 69 ms of 69, found by 966 reads
    @433902-11195247 port B read 6871 times, 5887 with one line selected
    bus violations: 0
    |}]
