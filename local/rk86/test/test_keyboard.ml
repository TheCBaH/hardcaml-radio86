(* The keyboard alone, and keys typed to the monitor on the machine, checked in RAM and on the PPI's
   pins. Nothing printed holds ROM bytes. *)
open Hardcaml
open Rig
module Keyboard = Rk86.Keyboard
module Matrix_sim = Cyclesim.With_interface (Keyboard.I) (Keyboard.O)

(* for one key down: the lines on which each row reads low, and port C bits 7-5 *)
let probe () =
  let sim = Matrix_sim.create Keyboard.create in
  let i = Cyclesim.inputs sim and o = Cyclesim.outputs sim in
  fun name ->
    set i.keyboard.keys 0;
    set i.keyboard.modifiers 0;
    (match Keyboard.find name with
    | Some (Matrix k) ->
        i.keyboard.keys := Bits.concat_msb (List.init 64 (fun b -> Bits.of_bool (63 - b = k)))
    | Some (Modifier k) -> set i.keyboard.modifiers (1 lsl k)
    | None -> failwith name);
    let rows lines =
      set i.lines lines;
      Cyclesim.cycle sim;
      get o.rows
    in
    let low =
      List.concat_map
        (fun line ->
          let r = rows (0xff land lnot (1 lsl line)) in
          List.filter_map
            (fun row -> if r land (1 lsl row) = 0 then Some (line, row) else None)
            (List.init 8 Fun.id))
        (List.init 8 Fun.id)
    in
    (low, rows 0x00, rows 0xff, get o.sense)

let%expect_test "key_matrix" =
  let probe = probe () in
  Array.iteri
    (fun line names ->
      let found =
        Array.to_list names
        |> List.mapi (fun row name ->
            let low, all, none, sense = probe name in
            let alone = low = [ (line, row) ] && all = 0xff land lnot (1 lsl row) in
            if not (alone && none = 0xff && sense = 7) then Printf.printf "%s: wrong\n" name;
            (* what the monitor makes of the position on lines 2 to 7 with no modifier (monitor.asm,
               scan_others to scan_kbd's end) *)
            let code = (line * 8) + 0x20 + row in
            let code =
              if code >= 0x40 then code
              else
                let c = code land 0x2f in
                if c land 0x0f < 0x0c then c lxor 0x10 else c
            in
            let typed = if code = 0x5f then "space" else String.make 1 (Char.chr code) in
            if line >= 2 && typed <> name then Printf.printf "%s: the monitor reads %s\n" name typed;
            name)
      in
      Printf.printf "line %d: %s\n" line (String.concat " " found))
    Keyboard.matrix;
  Array.iter
    (fun name ->
      let low, all, _, sense = probe name in
      Printf.printf "%s: no row %b, port C bits 7-5 %d%d%d\n" name
        (low = [] && all = 0xff)
        (sense lsr 2)
        ((sense lsr 1) land 1)
        (sense land 1))
    Keyboard.modifiers;
  [%expect
    {|
    line 0: home clear esc f1 f2 f3 f4 f5
    line 1: tab lf enter bksp left up right down
    line 2: 0 1 2 3 4 5 6 7
    line 3: 8 9 : ; , - . /
    line 4: @ A B C D E F G
    line 5: H I J K L M N O
    line 6: P Q R S T U V W
    line 7: X Y Z [ \ ] ^ space
    shift: no row true, port C bits 7-5 110
    ctrl: no row true, port C bits 7-5 101
    ruslat: no row true, port C bits 7-5 011
    |}]

(* the circuit names its keys as the pure libraries do, and has an input for each *)
let%expect_test "keyboard_spec" =
  let module K = Rk86_spec.Keys in
  let matrix = Array.concat (Array.to_list K.matrix) in
  let names = Array.to_list (Array.append matrix K.modifiers) in
  Printf.printf "%d names, found alike %b, as wide as the inputs %b\n" (List.length names)
    (List.for_all (fun n -> K.find n <> None && Keyboard.find n = K.find n) names)
    (Keyboard.Keys.port_widths.keys = Array.length matrix
    && Keyboard.Keys.port_widths.modifiers = Array.length K.modifiers);
  [%expect {| 67 names, found alike true, as wide as the inputs true |}]

let script text = match Keyboard.Script.parse text with Ok s -> s | Error e -> failwith e

let%expect_test "key_script" =
  List.iter
    (fun text ->
      match Keyboard.Script.parse text with
      | Ok _ -> print_endline "accepted"
      | Error e -> print_endline e)
    [
      Keyboard.typing ~at:100 [ "D"; "enter" ];
      "key d down @1\n";
      "key D down @m1+0\n";
      "ready 0 @1\n";
      "io 10 41\n";
    ];
  print_string (Keyboard.typing ~at:100 [ "D"; "enter" ]);
  [%expect
    {|
    accepted
    no key "d"
    key D: only @<CPU clock> times a key
    a key script holds only key statements
    a key script holds only key statements
    key D down @100
    key D up @124544
    key enter down @195656
    key enter up @320100
    |}]

let address name = Option.get (Rk86_observe.Labels.address name)

(* the monitor, run until it first waits for a key *)
let booted () =
  let t = Sim.create () in
  Rk86.Scenario.boot ~passes:0 t;
  t

type seen = {
  mutable prompts : int;  (** fetches of the prompt loop *)
  mutable ruslat : int;  (** fetches of the wait for RUS/LAT to be let go *)
  mutable waits : int;  (** fetches of entry_getc after the last of the prompt loop *)
  mutable found : int;  (** fetches of the debounce that a scan enters on finding a key *)
  mutable rows_low : int;  (** reads of port B that found a key *)
  mutable led : int option;  (** bit 3 of port C, the RUS/LAT lamp, at the last read of port B *)
}

let nothing () = { prompts = 0; ruslat = 0; waits = 0; found = 0; rows_low = 0; led = None }

(* runs to CPU clock [n] *)
let run_to ?(seen = nothing ()) (t : Sim.t) n =
  let prompt = address "PROMPT_LOOP" and getc = address "ENTRY_GETC" in
  let wait = address "PROCESS_RUSLAT" and bounce = address "SCAN_BOUNCE" in
  until t
    (fun t -> t.tstates >= n)
    ~each:(fun t ->
      Option.iter
        (fun a ->
          if a = prompt then begin
            seen.prompts <- seen.prompts + 1;
            seen.waits <- 0
          end;
          if a = getc then seen.waits <- seen.waits + 1;
          if a = wait then seen.ruslat <- seen.ruslat + 1;
          if a = bounce then seen.found <- seen.found + 1)
        (Rk86.Scenario.fetch t);
      if get t.o.obs_ppi_read = 1 && get t.o.commit.bus_addr = 0x8001 then begin
        if get t.o.obs_ppi_pb <> 0xff then seen.rows_low <- seen.rows_low + 1;
        seen.led <- Some ((get t.o.obs_ppi_pc lsr 3) land 1)
      end)

(* the cursor's address in video RAM, and the cell there *)
let cursor t =
  let a = address "CURSOR_ADDR" in
  Sim.ram_byte t a lor (Sim.ram_byte t (a + 1) lsl 8)

let line_buffer t =
  String.concat " "
    (List.init 3 (fun k -> Printf.sprintf "%02x" (Sim.ram_byte t (address "KBD_BUF" + k))))

let%expect_test "type_d_command" =
  let t = booted () in
  let prompt = cursor t and at = t.tstates and key = Keyboard.hold + Keyboard.gap in
  Sim.play t (script (Keyboard.typing ~at [ "D"; "enter" ]));
  let state what (seen : seen) =
    Printf.printf "%s: line buffer %s, cell at the prompt's cursor %02x, cursor %+d, prompts %d\n"
      what (line_buffer t) (Sim.ram_byte t prompt)
      (cursor t - prompt)
      seen.prompts
  in
  let seen = nothing () in
  state "at the prompt" seen;
  run_to ~seen t (at + key);
  state "after D" seen;
  run_to ~seen t (at + (2 * key));
  Printf.printf "after enter: line buffer %s, cell %02x, prompts %d, waiting for a key again %b\n"
    (line_buffer t) (Sim.ram_byte t prompt) seen.prompts (seen.waits > 1);
  [%expect
    {|
    at the prompt: line buffer 00 00 00, cell at the prompt's cursor 00, cursor +0, prompts 0
    after D: line buffer 44 00 00, cell at the prompt's cursor 44, cursor +1, prompts 0
    after enter: line buffer 44 0d 00, cell 44, prompts 1, waiting for a key again true
    |}]

let%expect_test "rus_lat_toggle" =
  let t = booted () in
  let prompt = cursor t and at = t.tstates in
  Sim.play t (script (Keyboard.typing ~at [ "ruslat" ]));
  let flag () = Sim.ram_byte t (address "RUSLAT_FLAG") in
  let lamp (seen : seen) = Option.fold seen.led ~none:"unread" ~some:string_of_int in
  let before = nothing () in
  run_to ~seen:before t (at + 1);
  Printf.printf "before: flag %02x\n" (flag ());
  let held = nothing () in
  run_to ~seen:held t (at + Keyboard.hold);
  Printf.printf "held: flag %02x, the monitor waits for the release %b, rows read %s\n" (flag ())
    (held.ruslat > 100)
    (if held.led = None then "no" else "yes");
  let after = nothing () in
  run_to ~seen:after t (at + Keyboard.hold + 10_000);
  Printf.printf "released: flag %02x, lamp (port C bit 3) %s, typed nothing %b\n" (flag ())
    (lamp after)
    (cursor t = prompt && Sim.ram_byte t (address "KBD_BUF") = 0);
  [%expect
    {|
    before: flag 00
    held: flag 00, the monitor waits for the release true, rows read no
    released: flag ff, lamp (port C bit 3) 1, typed nothing true
    |}]

(* D down for 20 CPU clocks, which no scan need see, then for 10 ms, which scans find, but fewer than
   the 22 the monitor takes *)
let%expect_test "key_dwell_short" =
  let t = booted () in
  let prompt = cursor t and at = t.tstates in
  let blip = 20 and again = at + 10_000 and short = 17_778 in
  Sim.play t
    (script
       (Printf.sprintf {|key D down @%d
key D up @%d
key D down @%d
key D up @%d
|} at (at + blip)
          again (again + short)));
  let cell = Sim.ram_byte t prompt in
  let first = nothing () and second = nothing () in
  run_to ~seen:first t again;
  run_to ~seen:second t (again + short + 20_000);
  Printf.printf "20 clocks: %d reads found a key\n" first.rows_low;
  Printf.printf "10 ms: scans that found it %d\n" second.found;
  Printf.printf "typed: line buffer %s, cell unchanged %b, cursor %+d\n" (line_buffer t)
    (Sim.ram_byte t prompt = cell)
    (cursor t - prompt);
  [%expect
    {|
    20 clocks: 0 reads found a key
    10 ms: scans that found it 6
    typed: line buffer 00 00 00, cell unchanged true, cursor +0
    |}]
