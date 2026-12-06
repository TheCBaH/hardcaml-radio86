(* The K4 stimulus through the harness: when each statement starts, how long its value lasts, and
   what a RESET or the preamble handover does to cycle anchors. Programs are NOPs unless said. *)
open I8080_rtl

let run ?boot ?(program = "") ~max_tstates stim =
  let memory = Harness.new_memory () in
  Harness.load_program memory ~origin:0 program;
  let stim = match Stimulus.parse stim with Ok s -> s | Error e -> failwith e in
  (Harness.run ?boot ~max_tstates ~stim ~memory ()).samples

(* the sample ranges where [f] holds *)
let spans f samples =
  let l =
    List.fold_left
      (fun acc (s : Harness.sample) ->
        if not (f s) then acc
        else
          match acc with
          | (a, b) :: rest when b = s.n - 1 -> (a, s.n) :: rest
          | _ -> (s.n, s.n) :: acc)
      [] samples
  in
  String.concat " "
    (List.rev_map (fun (a, b) -> if a = b then string_of_int a else Printf.sprintf "%d-%d" a b) l)

let show samples =
  List.iter
    (fun (name, f) -> Printf.printf "%-9s %s\n" name (spans f samples))
    [
      ("T1", fun (s : Harness.sample) -> s.sync);
      ("ready low", fun s -> not s.ready);
      ("hold", fun s -> s.hold);
      ("int", fun s -> s.int_);
      ("reset", fun s -> s.reset);
    ]

(* the sample of the SYNC that opens machine cycle [c] with only reset released *)
let t1 c =
  let samples = run ~max_tstates:60 "reset 0 @4\n" in
  (List.nth (List.filter (fun (s : Harness.sample) -> s.sync) samples) c).n

let%expect_test "stim_delayed_closed_cycle" =
  show (run ~max_tstates:40 "reset 0 @4\nready 0 @m0+20\nready 1 @m0+23\n");
  [%expect
    {|
    T1        5 9 13 17 21 25 31 35 39
    ready low 25-27
    hold
    int
    reset     0-3
    |}]

let%expect_test "stim_value_persists" =
  show
    (run ~max_tstates:50
       "reset 0 @4\n\
        int 1 @m1+0\n\
        ready 0 @m1+3\n\
        ready 1 @m1+15\n\
        hold 1 @m3+1\n\
        hold 0 @m3+14\n\
        int 0 @40\n");
  [%expect
    {|
    T1        5 9 13 27 42 46
    ready low 12-23
    hold      28-40
    int       9-39
    reset     0-3
    |}]

let%expect_test "stim_reset_numbering" =
  (* absolute reset: m1 counts from the first SYNC after it, again *)
  show (run ~max_tstates:40 "reset 0 @4\nready 0 @m1+1\nready 1 @m1+3\nreset 1 @18\nreset 0 @21\n");
  (* a cycle-anchored reset lasts one sample, then re-arms in the new numbering *)
  show (run ~max_tstates:40 "reset 0 @4\nreset 1 @m2+1\n");
  [%expect
    {|
    T1        5 9 15 22 26 32 36
    ready low 10-11 27-28
    hold
    int
    reset     0-3 18-20
    T1        5 9 13 16 20 24 27 31 35 38
    ready low
    hold
    int
    reset     0-3 14 25 36
    |}]

(* JMP 0100: three cycles of preamble, then the first fetch that counts *)
let boot = { Harness.code = "\xc3\x00\x01"; pc = 0x100 }

let%expect_test "stim_boot_preamble" =
  show (run ~boot ~max_tstates:40 "reset 0 @4\nready 0 @m1+1\nready 1 @m1+3\n");
  [%expect
    {|
    T1        5 9 14 17 21 27 31 35 39
    ready low 10-11 22-23
    hold
    int
    reset     0-3
    |}]

let%expect_test "stim_equal_sample_tie" =
  let k = 3 in
  let n = t1 1 + k in
  let at_n signal lines =
    let samples = run ~max_tstates:(n + 1) ("reset 0 @4\n" ^ String.concat "" lines) in
    let s = List.nth samples n in
    Printf.printf "%s: %b\n"
      (String.trim (String.concat "; " (List.map String.trim lines)))
      (signal s)
  in
  let both signal a b =
    at_n signal [ a; b ];
    at_n signal [ b; a ]
  in
  let ready (s : Harness.sample) = s.ready and hold (s : Harness.sample) = s.hold in
  both ready (Printf.sprintf "ready 0 @%d\n" n) (Printf.sprintf "ready 1 @m1+%d\n" k);
  both ready (Printf.sprintf "ready 1 @%d\n" n) (Printf.sprintf "ready 0 @m1+%d\n" k);
  both hold (Printf.sprintf "hold 0 @%d\n" n) (Printf.sprintf "hold 1 @m1+%d\n" k);
  both hold (Printf.sprintf "hold 1 @%d\n" n) (Printf.sprintf "hold 0 @m1+%d\n" k);
  (* two anchored statements that resolve in different cycles to one sample *)
  let d = n - t1 0 in
  both ready (Printf.sprintf "ready 0 @m0+%d\n" d) (Printf.sprintf "ready 1 @m1+%d\n" k);
  [%expect
    {|
    ready 0 @12; ready 1 @m1+3: true
    ready 1 @m1+3; ready 0 @12: false
    ready 1 @12; ready 0 @m1+3: false
    ready 0 @m1+3; ready 1 @12: true
    hold 0 @12; hold 1 @m1+3: true
    hold 1 @m1+3; hold 0 @12: false
    hold 1 @12; hold 0 @m1+3: false
    hold 0 @m1+3; hold 1 @12: true
    ready 0 @m0+7; ready 1 @m1+3: true
    ready 1 @m1+3; ready 0 @m0+7: false
    |}]

let%expect_test "stim_epoch_reset" =
  show
    (run ~max_tstates:70
       "reset 0 @4\n\
        int 1 @6\n\
        ready 0 @m1+3\n\
        hold 1 @m1+30\n\
        hold 0 @m1+33\n\
        reset 1 @18\n\
        reset 0 @21\n\
        ready 1 @40\n");
  print_endline "across the preamble handover";
  show
    (run ~boot ~max_tstates:60
       "reset 0 @4\nint 1 @6\nready 0 @m2+2\nready 1 @m2+5\nhold 1 @m2+20\nhold 0 @m2+23\n");
  [%expect
    {|
    T1        5 9 13 22 26 30 43 47 51 55 60 64 68
    ready low 12-18 29-39
    hold      56-58
    int       6-69
    reset     0-3 18-20
    across the preamble handover
    T1        5 9 12 15 19 23 27 31 35 39 43 47 51 55 59
    ready low 14 25-27
    hold      43-45
    int       6-59
    reset     0-3
    |}]

(* the samples below [n] in which key [name] is down, the schedule alone; [open_at] opens its cycle 0
   and [epoch_at] starts a new epoch *)
let key_spans ?open_at ?epoch_at ~n name text =
  let s = match Stimulus.parse text with Ok s -> s | Error e -> failwith e in
  let r = Stimulus.start s in
  let down =
    List.filter
      (fun k ->
        if open_at = Some k then Stimulus.open_cycle r ~cycle:0 ~n:k;
        if epoch_at = Some k then Stimulus.new_epoch r;
        Stimulus.value r ~n:k (Key name))
      (List.init n Fun.id)
  in
  Printf.printf "%-3s %s\n" name (String.concat " " (List.map string_of_int down))

let%expect_test "stim_key_statements" =
  let script =
    {|key D down @2
key enter down @4   # while D is down
key D up @5
key enter up @7
key D down @9
key D up @9         # the later line wins
key D down @11
|}
  in
  key_spans ~n:14 "D" script;
  key_spans ~n:14 "enter" script;
  let anchored = "key A down @m0+1\nkey A up @20\n" in
  key_spans ~open_at:3 ~n:8 "A" anchored;
  key_spans ~open_at:3 ~epoch_at:6 ~n:8 "A" anchored;
  List.iter
    (fun text ->
      match Stimulus.parse text with Ok _ -> print_endline "accepted" | Error e -> print_endline e)
    [ "key D press @1\n"; "key D down\n"; "key D down @x\n" ];
  (match run ~max_tstates:10 script with
  | _ -> print_endline "the core's harness took keys"
  | exception Invalid_argument e -> print_endline e);
  [%expect
    {|
    D   2 3 4 11 12 13
    enter 4 5 6
    A   4 5 6 7
    A   4 5
    line 1: a key statement is: key <name> down|up @<when>
    line 1: a key statement is: key <name> down|up @<when>
    line 1: bad <when> "@x"
    Harness.run: the system has no keyboard
    |}]
