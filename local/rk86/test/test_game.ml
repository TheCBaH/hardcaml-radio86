(* The game cases: their statements, the selection of the snapshots, the checks of a run's log and the
   reading of a MAME bitmap with reverse video. Only names and verdicts are printed. *)

open Rk86

let tetris =
  {|tape thirdparty/emu80v4/dist/rk86/sdcard/GAMES/TETRIS1.RK ee3273b7e83d57245942fb29f566c383f8893b61115115e4dcd0099a40c5f8f6
entry 0000
key G
key 0
key enter
checkpoint fe63 1
play 1 300
response fe01 2 0018-001a
ranges 0000-04ff 76d0-7ff3
attributes compare
|}

let parse text = match Case.parse text with Ok c -> c | Error e -> failwith e

let error text =
  match Case.parse text with Ok _ -> print_endline "accepted" | Error e -> print_endline e

(* [text] with the first [sub] replaced by [by] *)
let replace_once text ~sub ~by =
  let n = String.length sub in
  let rec find i =
    if i + n > String.length text then failwith ("no " ^ sub)
    else if String.sub text i n = sub then i
    else find (i + 1)
  in
  let i = find 0 in
  String.sub text 0 i ^ by ^ String.sub text (i + n) (String.length text - i - n)

let replace_line ~prefix line text =
  String.concat "\n"
    (List.map
       (fun l -> if String.starts_with ~prefix l then line else l)
       (String.split_on_char '\n' text))

let%expect_test "game_statements" =
  let c = parse tetris in
  let r = Option.get c.response and p = Option.get c.play in
  Printf.printf "checkpoint %s of %d, response %04x of %d in %04x-%04x\n"
    (match c.checkpoint with Fetch a -> Printf.sprintf "%04x" a | Prompt -> "prompt")
    c.hits r.addr r.hit (fst r.range) (snd r.range);
  Printf.printf "play %s after %d, ranges %d, attributes %b, image %d bytes\n"
    (Option.value ~default:"none" p.play_key)
    p.play_after
    (List.length (Option.get c.ranges))
    c.attributes
    (String.length (Case.image c));
  [%expect
    {|
    checkpoint fe63 of 1, response fe01 of 2 in 0018-001a
    play 1 after 533333, ranges 2, attributes true, image 32768 bytes
    |}]

let%expect_test "game_statement_errors" =
  error (replace_line ~prefix:"play" "play 1 40" tetris);
  error (replace_line ~prefix:"response" "" tetris);
  error (replace_line ~prefix:"play" "play" tetris);
  error (replace_line ~prefix:"play" "play 1 300\nstamp 3" tetris);
  error (replace_line ~prefix:"ranges" "ranges 0100-00ff" tetris);
  error (replace_line ~prefix:"checkpoint" "checkpoint fe63 0" tetris);
  error (replace_line ~prefix:"checkpoint" "checkpoint prompt" tetris);
  error (replace_line ~prefix:"entry" "tape x 00" tetris);
  error "fill 00\nkey G\ncheckpoint 0100 3\n";
  [%expect
    {|
    line 7: play waits at least 60 ms: three fields
    play and response go together
    line 7: not a statement
    a game case has no cutoff, stamp or expect
    line 9: "0100-00ff" is a range backwards
    line 6: a checkpoint takes the fetch that counts, 1 to 1000000
    a game case needs entry, keys and a checkpoint at an address
    line 2: one tape
    a checkpoint of several fetches is a game's
    |}]

let%expect_test "tape_digest" =
  let wrong = String.make 64 '0' in
  let c =
    parse
      (replace_line ~prefix:"tape"
         ("tape thirdparty/emu80v4/dist/rk86/sdcard/GAMES/TETRIS1.RK " ^ wrong)
         tetris)
  in
  (match Case.image c with _ -> print_endline "accepted" | exception Failure e -> print_endline e);
  let missing = parse (replace_line ~prefix:"tape" ("tape nowhere/none.rk " ^ wrong) tetris) in
  (match Case.image missing with
  | _ -> print_endline "accepted"
  | exception Failure e -> print_endline e);
  [%expect
    {|
    tape thirdparty/emu80v4/dist/rk86/sdcard/GAMES/TETRIS1.RK: its SHA-256 is not the case's
    tape nowhere/none.rk: no such file
    |}]

(* {2 Selection} *)

let%expect_test "selector" =
  let show name n ~armed stamps =
    let s = Game.Selector.of_stamps ~n ~armed stamps in
    Printf.printf "%s: selected %s, ignored %d\n" name
      (Option.fold ~none:"none" ~some:string_of_int (Game.Selector.selected s))
      (Game.Selector.ignored s)
  in
  (* a hit at [armed] is ignored, at [armed + 1] counted *)
  show "at armed" 1 ~armed:100 [ 90; 100; 101; 150 ];
  show "at armed + 1" 1 ~armed:100 [ 101 ];
  show "second" 2 ~armed:100 [ 99; 101; 150; 200 ];
  show "never" 3 ~armed:100 [ 101; 102 ];
  (* the same at the press, for B *)
  show "press" 1 ~armed:5000 [ 4999; 5000; 5001 ];
  let online =
    List.fold_left
      (fun s (stamp, armed) -> Game.Selector.hit s ~stamp ~armed)
      (Game.Selector.create ~n:1)
      [ (10, None); (20, None); (30, Some 25) ]
  in
  Printf.printf "online: selected %s, ignored %d\n"
    (Option.fold ~none:"none" ~some:string_of_int (Game.Selector.selected online))
    (Game.Selector.ignored online);
  [%expect
    {|
    at armed: selected 101, ignored 2
    at armed + 1: selected 101, ignored 0
    second: selected 150, ignored 1
    never: selected none, ignored 0
    press: selected 5001, ignored 2
    online: selected 30, ignored 2
    |}]

(* {2 Alignment on the RTL} *)

(* A key press that a script puts at a T-state is applied by the tick of that T-state: its stimulus line
   is indexed at the clock after the one that executed, and a fetch of the executed clock is stamped
   with that one. *)
let%expect_test "rtl_alignment" =
  let lines = ref [] in
  let t = Sim.create ~stimulus:(fun l -> lines := l :: !lines) () in
  (match Keyboard.Script.parse (Case.script [ { Case.key = "1"; down = 300; up = At 500 } ]) with
  | Ok s -> Sim.play t s
  | Error e -> failwith e);
  let keys () =
    List.filter (fun l -> List.nth_opt (String.split_on_char ' ' l) 1 = Some "keys") !lines
  in
  while t.tstates < 300 do
    Sim.cycle t
  done;
  let tick = t.cycles - 1 in
  Sim.cycle t;
  let index = int_of_string (List.hd (String.split_on_char ' ' (List.hd (keys ())))) in
  Printf.printf "the press is indexed %d clock after the tick of T-state %d\n" (index - tick)
    t.tstates;
  [%expect {| the press is indexed 1 clock after the tick of T-state 300 |}]

(* {2 The checks of a log} *)

let nominal ~domain ~hold =
  let release = 9500 + hold in
  Printf.sprintf
    {|gdomain %s
gmark entry 1000
gmark launch_up 5000
gmark ignored 3
ghit A 1100
ghit A 4900
ghit A 5000
ghit A 5001
gmark A 5001
ggrid A 7 6000 9000
gmark press 9500 1
ghit B 9500
ghit B 9600
ghit B 9700
gmark release %d
gmark B 9700
ggrid B 12 10000 13000
ginput 0 none
ginput 3000 enter
ginput 5000 none
ginput 9500 1
ginput %d none
|}
    domain release release

let verdicts ?(tolerance = 0) text =
  let case = parse tetris in
  let case =
    {
      case with
      response = Option.map (fun (r : Case.response) -> { r with hit = 2 }) case.response;
    }
  in
  List.iter
    (fun (n, r) ->
      match r with Ok () -> Printf.printf "%s ok\n" n | Error e -> Printf.printf "%s: %s\n" n e)
    (Game.checks ~case ~tolerance (Game.parse text))

let%expect_test "checks_nominal" =
  verdicts (nominal ~domain:"master" ~hold:(Keyboard.hold * Top.cpu_divide));
  print_endline "-- CPU clocks, one field late";
  verdicts ~tolerance:35556 (nominal ~domain:"cpu" ~hold:(Keyboard.hold + 3000));
  [%expect
    {|
    game_marks_in_order ok
    game_keyboard_state ok
    game_hold ok
    game_hits ok
    -- CPU clocks, one field late
    game_marks_in_order ok
    game_keyboard_state ok
    game_hold ok
    game_hits ok
    |}]

let%expect_test "checks_unconverted_hold" =
  (* the RTL's log counts master clocks: a hold in CPU clocks is nine times short, and a MAME hold in
     master clocks is nine times long *)
  verdicts (nominal ~domain:"master" ~hold:Keyboard.hold);
  verdicts ~tolerance:35556 (nominal ~domain:"cpu" ~hold:(Keyboard.hold * Top.cpu_divide));
  verdicts ~tolerance:35556 (nominal ~domain:"cpu" ~hold:(Keyboard.hold - 1));
  [%expect
    {|
    game_marks_in_order ok
    game_keyboard_state ok
    game_hold: held 124444 master clocks, not 1119996
    game_hits ok
    game_marks_in_order ok
    game_keyboard_state ok
    game_hold: held 1119996 CPU clocks, not 124444 to 160000
    game_hits ok
    game_marks_in_order ok
    game_keyboard_state ok
    game_hold: held 124443 CPU clocks, not 124444 to 160000
    game_hits ok
    |}]

let%expect_test "checks_broken_logs" =
  let base = nominal ~domain:"master" ~hold:(Keyboard.hold * Top.cpu_divide) in
  let edit a b = replace_once base ~sub:a ~by:b in
  let run name text =
    print_endline ("-- " ^ name);
    verdicts text
  in
  run "a key held at A" (edit "ginput 5000 none" "ginput 5000 enter");
  run "another key pressed" (edit "ginput 9500 1" "ginput 9500 2");
  run "B before the press" (edit "gmark B 9700" "gmark B 9400");
  run "A taken from a hit at the arming" (edit "gmark A 5001" "gmark A 5000");
  run "ignored wrong" (edit "gmark ignored 3" "gmark ignored 2");
  run "grid before A" (edit "ggrid A 7 6000 9000" "ggrid A 7 5001 9000");
  [%expect
    {|
    -- a key held at A
    game_marks_in_order ok
    game_keyboard_state: a key is held at A
    game_hold ok
    game_hits ok
    -- another key pressed
    game_marks_in_order ok
    game_keyboard_state: not exactly 1 from the press to B or the release
    game_hold ok
    game_hits ok
    -- B before the press
    game_marks_in_order: press 9500 is not before B 9400
    game_keyboard_state ok
    game_hold ok
    game_hits: B is 9400, the hits give 9700
    -- A taken from a hit at the arming
    game_marks_in_order: armed 5000 is not before A 5000
    game_keyboard_state ok
    game_hold ok
    game_hits: A is 5000, the hits give 5001
    -- ignored wrong
    game_marks_in_order ok
    game_keyboard_state ok
    game_hold ok
    game_hits: ignored_hits is 2, the hits give 3
    -- grid before A
    game_marks_in_order: A 5001 is not before grid_A.start 5001
    game_keyboard_state ok
    game_hold ok
    game_hits ok
    |}]

(* {2 The response} *)

let%expect_test "response_statuses" =
  let case = parse tetris in
  let case =
    {
      case with
      response = Option.map (fun (r : Case.response) -> { r with hit = 2 }) case.response;
    }
  in
  let log = nominal ~domain:"master" ~hold:(Keyboard.hold * Top.cpu_divide) ^ "done ok\n" in
  let a = String.make Ram.words '\000' in
  let changed = Bytes.of_string a in
  Bytes.set changed 0x19 '\001';
  let outside = Bytes.of_string a in
  Bytes.set outside 0x30 '\001';
  let show name ~lines ~resp_ram =
    Printf.printf "%s: %s\n" name
      (match Compare.rtl_response ~case ~lines ~ram:a ~resp_ram with
      | Compare.Seen n -> Printf.sprintf "seen, %d bytes" n
      | Unseen -> "unseen"
      | Invalid e -> "invalid, " ^ e)
  in
  show "changed in the range" ~lines:log ~resp_ram:(Bytes.to_string changed);
  show "changed outside it" ~lines:log ~resp_ram:(Bytes.to_string outside);
  show "unchanged" ~lines:log ~resp_ram:a;
  show "no snapshot B" ~lines:log ~resp_ram:"";
  show "no end of run" ~lines:(replace_once log ~sub:"done ok\n" ~by:"") ~resp_ram:a;
  show "a key during the wait"
    ~lines:(replace_once log ~sub:"ginput 5000 none" ~by:"ginput 5000 none\nginput 5500 1")
    ~resp_ram:(Bytes.to_string changed);
  show "no press"
    ~lines:(replace_once log ~sub:"gmark press 9500 1\n" ~by:"")
    ~resp_ram:(Bytes.to_string changed);
  [%expect
    {|
    changed in the range: seen, 1 bytes
    changed outside it: unseen
    unchanged: unseen
    no snapshot B: invalid, snapshot B is not 32 KiB
    no end of run: invalid, the run did not finish
    a key during the wait: invalid, game_keyboard_state: a key is held between A and the press
    no press: invalid, game_marks_in_order: no press mark
    |}]

(* {2 Reverse video in a bitmap} *)

let%expect_test "attribute_grid" =
  let width = Mame.width in
  let draw pixels ~column ~row dots =
    let pixels = Bytes.of_string pixels in
    Array.iteri
      (fun line bits ->
        for dot = 0 to Glyph.width - 1 do
          if bits land (1 lsl (Glyph.width - 1 - dot)) <> 0 then
            Bytes.set_int32_le pixels
              (((((row * 10) + line) * width) + (column * Glyph.width) + dot) * 4)
              0xffa0a0a0l
        done)
      dots;
    Bytes.to_string pixels
  in
  let classes = Glyph.classes ~params:Mame.params in
  let a = Char.code 'A' and blank = Char.code ' ' in
  let render ?rvv ?lten code = Glyph.render ~params:Mame.params ?rvv ?lten code in
  let screen =
    List.fold_left
      (fun px (column, dots) -> draw px ~column ~row:0 dots)
      (String.make (width * Mame.height * 4) '\000')
      [
        (0, render a);
        (1, render ~rvv:true a);
        (2, render ~lten:true a);
        (3, render ~rvv:true ~lten:true a);
        (4, render blank);
        (5, render ~rvv:true blank);
      ]
  in
  let cells = Mame.attribute_grid screen in
  let show column =
    String.concat " "
      (List.map
         (fun (c, rvv) ->
           Printf.sprintf "%s%s"
             (if c = classes.(a) then "A"
              else if c = classes.(blank) then "blank"
              else string_of_int c)
             (if rvv then "-rev" else ""))
         cells.(column))
  in
  for column = 0 to 5 do
    Printf.printf "%d: %s\n" column (show column)
  done;
  [%expect {|
    0: A
    1: A-rev
    2: A
    3: A-rev
    4: blank
    5: blank-rev
    |}]
