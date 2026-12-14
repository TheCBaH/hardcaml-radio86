(* The session log and its bundle: the format, the clock schedule that validates it, and the images. *)
open Rk86_engine

let digest_of n = Session.digest (String.make 1 (Char.chr n))
let header = { Session.image = digest_of 1; rom = Session.rom_identity; policy = "monitor" }

let check name gen prop =
  let t = QCheck.Test.make ~name ~count:300 (QCheck.make gen) prop in
  match QCheck.Test.check_exn ~rand:(Random.State.make [| 86 |]) t with
  | () -> Printf.printf "%s: ok\n" name
  | exception e -> Printf.printf "%s: FAILED %s\n" name (Printexc.to_string e)

(* lines far enough apart to satisfy the schedule, of every kind *)
let gen_session =
  let open QCheck.Gen in
  let action =
    oneof
      [
        map2
          (fun k m -> Session.Keys { keys = k; modifiers = m })
          (oneof [ int64; return (-1L); return 0L ])
          (int_bound 7);
        return Session.Reset;
        map2
          (fun d e -> Session.Load { sha256 = digest_of d; entry = e })
          (int_range 1 6) (int_bound 0xffff);
        map (fun n -> Session.Checkpoint (Printf.sprintf "cp%d" n)) (int_bound 99);
      ]
  in
  let* n = int_bound 12 in
  let* actions = list_size (return n) action in
  let* gaps = list_size (return n) (int_range 40_000 5_000_000) in
  let* stop = bool in
  let cycle = ref 0 in
  let lines =
    List.map2
      (fun action gap ->
        cycle := !cycle + gap;
        { Session.cycle = Rk86_clock.of_int !cycle; action })
      actions gaps
  in
  let lines =
    if stop then lines @ [ { Session.cycle = Rk86_clock.of_int (!cycle + 40_000); action = Stop } ]
    else lines
  in
  let* policy = oneof_list [ "monitor"; "game" ] in
  return { Session.header = { header with policy }; lines }

let%expect_test "round_trip" =
  check "print then parse" gen_session (fun s -> Session.parse (Session.print s) = Ok s);
  [%expect {| print then parse: ok |}]

let%expect_test "print" =
  let s =
    {
      Session.header = { header with image = String.make 64 'a'; rom = "<roms>" };
      lines =
        [
          { cycle = Rk86_clock.of_int 433_902; action = Keys { keys = -1L; modifiers = 0 } };
          { cycle = Rk86_clock.of_int 500_000; action = Keys { keys = 0x20L; modifiers = 3 } };
          { cycle = Rk86_clock.of_int 600_000; action = Reset };
          {
            cycle = Rk86_clock.of_int 700_000;
            action = Load { sha256 = String.make 64 'b'; entry = 0x100 };
          };
          { cycle = Rk86_clock.of_int 800_000; action = Checkpoint "after-load" };
          { cycle = Rk86_clock.of_int 900_000; action = Stop };
        ];
    }
  in
  print_string (Session.print s);
  [%expect
    {|
    rk86-session/1
    image aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa
    rom <roms>
    policy monitor
    433902 keys ffffffffffffffff 0
    500000 keys 0000000000000020 3
    600000 reset
    700000 load bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb 100
    800000 checkpoint after-load
    900000 stop
    |}]

(* the lines of a log after a header of the machine's ROMs *)
let log body =
  String.concat "\n"
    ([ Session.format; "image " ^ header.image; "rom " ^ header.rom; "policy monitor" ]
    @ body @ [ "" ])

let load d = Printf.sprintf "load %s 0" (digest_of d)

let verdict body =
  match Session.parse (log body) with
  | Ok s -> Printf.printf "ok, %d lines\n" (List.length s.lines)
  | Error m -> print_endline m

let n = Session.load_clocks
let r = Session.reset_clocks

let%expect_test "schedule" =
  Printf.printf "reset %d, load %d, window of a load %d\n" r n (n + r);
  (* the cold boot: RESET from 0, released at 4 *)
  verdict [ "4 keys 1 0" ];
  verdict [ "5 keys 1 0" ];
  verdict [ "0 reset" ];
  verdict [ "5 reset" ];
  (* a reset at c holds RESET to c + 3 and falls at c + 4: the window is [c, c + 4] *)
  verdict [ "100 reset"; "104 keys 1 0" ];
  verdict [ "100 reset"; "105 keys 1 0" ];
  verdict [ "100 reset"; "104 reset" ];
  verdict [ "100 reset"; "105 reset" ];
  (* a load at c writes up to c + 32767, and falls at c + 32772 *)
  verdict [ "100 " ^ load 2; Printf.sprintf "%d keys 1 0" (100 + n + r) ];
  verdict [ "100 " ^ load 2; Printf.sprintf "%d keys 1 0" (100 + n + r + 1) ];
  verdict [ "100 " ^ load 2; Printf.sprintf "%d " (100 + 1000) ^ load 3 ];
  verdict [ "100 " ^ load 2; Printf.sprintf "%d reset" (100 + n + r + 1) ];
  (* RESET wins over keys of the same clock, in either order *)
  verdict [ "100 keys 1 0"; "100 reset" ];
  verdict [ "100 reset"; "100 keys 1 0" ];
  verdict [ "100 keys 1 0"; "100 keys 2 0" ];
  [%expect
    {|
    reset 4, load 32768, window of a load 32772
    line 5: keys at 4 inside the RESET window [0, 4]
    ok, 1 lines
    line 5: reset or load at 0 inside the RESET window [0, 4]
    ok, 1 lines
    line 6: keys at 104 inside the RESET window [100, 104]
    ok, 2 lines
    line 6: reset or load at 104 inside the RESET window [100, 104]
    ok, 2 lines
    line 6: keys at 32872 inside the RESET window [100, 32872]
    ok, 2 lines
    line 6: reset or load at 1100 inside the RESET window [100, 32872]
    ok, 2 lines
    line 6: reset or load at 100, the clock of keys
    line 6: keys at 100 inside the RESET window [100, 104]
    ok, 2 lines
    |}]

let%expect_test "refused" =
  verdict [ "200 keys 1 0"; "100 keys 2 0" ];
  verdict [ "200 stop"; "300 keys 1 0" ];
  verdict [ "200 keys 1 0"; "200 stop" ];
  verdict [ "200 checkpoint a"; "200 stop" ];
  verdict [ "200 keys 1 0 0" ];
  verdict [ "200 keys 1 8" ];
  verdict [ "200 keys 11111111111111111 0" ];
  verdict [ "200 keys zz 0" ];
  verdict [ "200 load abc 0" ];
  verdict [ "200 load " ^ digest_of 3 ^ " 10000" ];
  verdict [ "200 checkpoint a b" ];
  verdict [ "x keys 1 0" ];
  verdict [ "200 jump" ];
  verdict [ "" ];
  verdict [ "-5 reset" ];
  [%expect
    {|
    line 6: clock 100 is before the clock 200 of the line before
    line 6: a line after stop
    line 6: stop at 200, the clock of an action
    ok, 2 lines
    line 5: wrong arguments of keys
    line 5: keys takes 16 hex digits at most and modifiers 0 to 7
    line 5: keys takes 16 hex digits at most and modifiers 0 to 7
    line 5: keys takes 16 hex digits at most and modifiers 0 to 7
    line 5: load takes a SHA-256 and an entry of four hex digits at most
    line 5: load takes a SHA-256 and an entry of four hex digits at most
    line 5: wrong arguments of checkpoint
    line 5: no clock at the start of "x keys 1 0"
    line 5: unknown line "jump"
    line 5: no clock at the start of ""
    line 5: no clock at the start of "-5 reset"
    |}]

let%expect_test "header" =
  let parse lines =
    match Session.parse (String.concat "\n" lines) with
    | Ok _ -> print_endline "ok"
    | Error m -> print_endline m
  in
  let h = [ Session.format; "image " ^ header.image; "rom r"; "policy monitor" ] in
  parse h;
  parse (List.tl h);
  parse ("rk86-session/2" :: List.tl h);
  parse [ List.nth h 0; "image abc"; "rom r"; "policy monitor" ];
  parse [ List.nth h 0; List.nth h 1; "rom"; "policy monitor" ];
  parse [ List.nth h 0; List.nth h 1; "rom r"; "policy two words" ];
  parse [];
  [%expect
    {|
    ok
    the header is incomplete
    line 1: format "rk86-session/2", not "rk86-session/1"
    line 2: not a SHA-256: "abc"
    line 3: expected "rom" and a value
    line 4: the policy is one word
    the header is incomplete
    |}]

(* the clocks of a log are exact up to the clock's range, and past it an error, never an exception *)
let%expect_test "wide_clocks" =
  let log lines =
    String.concat "\n"
      ([ Session.format; "image " ^ header.image; "rom r"; "policy monitor" ] @ lines @ [ "" ])
  in
  let text = log [ "2147483648 reset"; "4294967296 checkpoint w"; "9007199254740991 stop" ] in
  (match Session.parse text with
  | Ok s -> Printf.printf "reserialized: %b\n" (Session.print s = text)
  | Error m -> print_endline m);
  let refused line = Result.is_error (Session.parse (log [ line ])) in
  (* 2^53 is past the range only where the clock is a float *)
  let float = Rk86_clock.of_string "9007199254740992" = None in
  List.iter
    (fun line -> Printf.printf "%S as the clock allows: %b\n" line (refused line = float))
    [ "9007199254740992 stop"; "9007199254740993 stop"; "9007199254740991 reset" ];
  List.iter
    (fun line -> Printf.printf "%S refused: %b\n" line (refused line))
    [
      "99999999999999999999 stop"; "4611686018427387903 reset"; "-1 stop"; "0x10 stop"; "1_000 stop";
    ];
  [%expect
    {|
    reserialized: true
    "9007199254740992 stop" as the clock allows: true
    "9007199254740993 stop" as the clock allows: true
    "9007199254740991 reset" as the clock allows: true
    "99999999999999999999 stop" refused: true
    "4611686018427387903 reset" refused: true
    "-1 stop" refused: true
    "0x10 stop" refused: true
    "1_000 stop" refused: true
    |}]

(* the images of a bundle *)

let image n = String.make 100 (Char.chr n)

let with_directory f =
  let dir = Filename.temp_dir "rk86-bundle" "" in
  Fun.protect
    ~finally:(fun () -> ignore (Sys.command ("rm -rf " ^ Filename.quote dir)))
    (fun () -> f dir)

let session ~initial ~loads =
  {
    Session.header = { header with image = Session.digest initial };
    lines =
      List.mapi
        (fun k img ->
          {
            Session.cycle = Rk86_clock.of_int (100_000 * (k + 1));
            action = Load { sha256 = Session.digest img; entry = 0 };
          })
        loads
      @ [ { cycle = Rk86_clock.of_int (100_000 * (List.length loads + 1)); action = Stop } ];
  }

let show = function Ok () -> print_endline "ok" | Error m -> print_endline m

let contains text part =
  let n = String.length part in
  let rec go i = i + n <= String.length text && (String.sub text i n = part || go (i + 1)) in
  go 0

let%expect_test "bundle" =
  with_directory (fun dir ->
      let a = image 1 and b = image 2 and c = image 3 in
      let s = session ~initial:a ~loads:[ b; c ] in
      let at name = Filename.concat dir name in
      show (Bundle.save ~dir:(at "ok") s ~images:[ a; b; c; image 9 ]);
      (match Bundle.open_ (at "ok") with
      | Ok t ->
          Printf.printf "opened: %b, image b %b, an unlisted one %b\n"
            (Bundle.session t = s)
            (Bundle.resolve t ~sha256:(Session.digest b) = b)
            (match Bundle.resolve t ~sha256:(Session.digest (image 9)) with
            | _ -> true
            | exception Invalid_argument _ -> false)
      | Error m -> print_endline m);
      print_endline
        (match Bundle.save ~dir:(at "ok") s ~images:[ a; b; c ] with
        | Ok () -> "saved over a bundle"
        | Error _ -> "a bundle is not written over");
      (* an image missing from the directory *)
      show (Bundle.save ~dir:(at "missing") s ~images:[ a; b ]);
      ignore
        (Sys.command
           (Printf.sprintf "rm %s" (Filename.quote (at "ok/images/" ^ Session.digest c ^ ".bin"))));
      (match Bundle.open_ (at "ok") with
      | Ok _ -> print_endline "opened"
      | Error m -> Printf.printf "open: %b\n" (m = "image " ^ Session.digest c ^ " is missing"));
      (* a corrupt one *)
      Out_channel.with_open_bin
        (at "ok/images/" ^ Session.digest c ^ ".bin")
        (fun oc -> output_string oc "not the image");
      (match Bundle.open_ (at "ok") with
      | Ok _ -> print_endline "opened"
      | Error m -> Printf.printf "open: names the digest %b\n" (contains m (Session.digest c)));
      (* explicit images, found by content *)
      (match Bundle.make s ~images:[ c; b; a ] with
      | Ok t -> Printf.printf "made: %b\n" (Bundle.resolve t ~sha256:(Session.digest a) = a)
      | Error m -> print_endline m);
      match Bundle.make s ~images:[ a; c ] with
      | Ok _ -> print_endline "made"
      | Error m -> Printf.printf "make: %b\n" (m = "image " ^ Session.digest b ^ " is missing"));
  [%expect
    {|
    ok
    opened: true, image b true, an unlisted one false
    a bundle is not written over
    image af463dc9670b6c91799ed7bd94e868ae7201a333aa7effe2958c02d401b2aa64 is missing
    open: true
    open: names the digest true
    made: true
    make: true
    |}]
