(* The terminal module on a pseudo-terminal that the test plays: raw mode, the negotiation of the
   kitty keyboard mode with a late, a missing and a partial reply, sequences split across reads, and
   the restoration after a signal, in a child process. *)
open Rk86_console_lib
module P = Term.Parser

let show events = List.iter (fun e -> print_endline ("  " ^ P.to_string e)) events
let wrote pty = Printf.printf "wrote %S\n" (Pty.drain pty)

let keys t =
  match Term.keys t with
  | None -> "negotiating"
  | Some Legacy -> "legacy"
  | Some (Kitty f) -> Printf.sprintf "kitty %d" f

let with_pty f =
  let pty = Pty.create () in
  Fun.protect ~finally:(fun () -> Pty.close pty) (fun () -> f pty)

let start ?(kitty = Term.Kitty.Auto) ?(probe_timeout = 0.5) ?(esc_timeout = 0.5) pty =
  Term.start ~input:pty.Pty.slave ~output:pty.slave ~kitty ~probe_timeout ~esc_timeout ()

let%expect_test "raw mode and restore" =
  with_pty (fun pty ->
      let t = start ~kitty:Off pty in
      let a = Pty.attrs pty in
      Printf.printf "raw: canonical %b echo %b isig %b\n" a.c_icanon a.c_echo a.c_isig;
      wrote pty;
      Term.stop t;
      Term.stop t;
      Printf.printf "restored: %b\n" (Pty.cooked pty);
      wrote pty);
  [%expect
    {|
    raw: canonical false echo false isig false
    wrote "\027[?1049h\0277\027[9999;9999H\027[6n\0278"
    restored: true
    wrote "\027[?25h\027[0m\027[?1049l"
    |}]

let%expect_test "kitty: full negotiation, arrow release" =
  with_pty (fun pty ->
      let t = start pty in
      wrote pty;
      Pty.send pty "\027[?0u\027[?62;22c";
      show (Term.poll ~timeout:0.1 t);
      print_endline (keys t);
      wrote pty;
      Pty.send pty "\027[?31u\027[?62;22c";
      show (Term.poll ~timeout:0.1 t);
      print_endline (keys t);
      Pty.send pty "\027[1;1A\027[1;1:3A";
      show (Term.poll ~timeout:0.1 t);
      Term.stop t;
      wrote pty);
  [%expect
    {|
    wrote "\027[?1049h\027[?u\027[c\0277\027[9999;9999H\027[6n\0278"
    negotiating
    wrote "\027[>31u\027[?u\027[c"
    kitty 31
      press Up
      release Up
    wrote "\027[<u\027[?25h\027[0m\027[?1049l"
    |}]

let%expect_test "kitty: a late reply is consumed" =
  with_pty (fun pty ->
      let t = start ~probe_timeout:0.05 pty in
      wrote pty;
      show (Term.settle t);
      print_endline (keys t);
      Pty.send pty "\027[?0u\027[?62c";
      show (Term.poll ~timeout:0.05 t);
      print_endline (keys t);
      wrote pty;
      Term.stop t;
      wrote pty);
  [%expect
    {|
    wrote "\027[?1049h\027[?u\027[c\0277\027[9999;9999H\027[6n\0278"
    legacy
    legacy
    wrote ""
    wrote "\027[?25h\027[0m\027[?1049l"
    |}]

let%expect_test "kitty: no reply" =
  with_pty (fun pty ->
      let t = start ~probe_timeout:0.05 pty in
      wrote pty;
      Pty.send pty "x";
      show (Term.settle t);
      print_endline (keys t);
      Term.stop t;
      wrote pty);
  [%expect
    {|
    wrote "\027[?1049h\027[?u\027[c\0277\027[9999;9999H\027[6n\0278"
      press x text=U+0078
    legacy
    wrote "\027[?25h\027[0m\027[?1049l"
    |}]

let%expect_test "kitty: not supported" =
  with_pty (fun pty ->
      let t = start pty in
      wrote pty;
      Pty.send pty "\027[?62;22c";
      show (Term.poll ~timeout:0.1 t);
      print_endline (keys t);
      Term.stop t;
      wrote pty);
  [%expect
    {|
    wrote "\027[?1049h\027[?u\027[c\0277\027[9999;9999H\027[6n\0278"
    legacy
    wrote "\027[?25h\027[0m\027[?1049l"
    |}]

let%expect_test "kitty: the flags reported after the push" =
  List.iter
    (fun flags ->
      with_pty (fun pty ->
          let t = start pty in
          ignore (Pty.drain pty);
          Pty.send pty "\027[?0u\027[?62c";
          ignore (Term.poll ~timeout:0.1 t);
          ignore (Pty.drain pty);
          Pty.send pty (Printf.sprintf "\027[?%du\027[?62c" flags);
          ignore (Term.poll ~timeout:0.1 t);
          Printf.printf "flags %d: %s, " flags (keys t);
          wrote pty;
          Term.stop t))
    [ 1 + 8; 1 + 2 + 8; 1 + 2 + 4 + 8; 1 + 2 + 8 + 16; 31 ];
  [%expect
    {|
    flags 9: legacy, wrote "\027[<u"
    flags 11: legacy, wrote "\027[<u"
    flags 15: kitty 15, wrote ""
    flags 27: kitty 27, wrote ""
    flags 31: kitty 31, wrote ""
    |}]

let%expect_test "kitty: forced" =
  with_pty (fun pty ->
      let on = start ~kitty:On pty in
      wrote pty;
      print_endline (keys on);
      Term.stop on;
      wrote pty);
  [%expect
    {|
    wrote "\027[?1049h\027[>31u\0277\027[9999;9999H\027[6n\0278"
    kitty 31
    wrote "\027[<u\027[?25h\027[0m\027[?1049l"
    |}]

let%expect_test "a sequence split across reads, and a lone Esc" =
  with_pty (fun pty ->
      let t = start ~kitty:Off ~esc_timeout:0.2 pty in
      ignore (Pty.drain pty);
      Pty.send pty "\027[1;";
      show (Term.poll ~timeout:0.001 t);
      print_endline "split";
      Pty.send pty "1:3A";
      show (Term.poll ~timeout:0.05 t);
      Pty.send pty "\027";
      show (Term.poll ~timeout:0.0 t);
      print_endline "esc held";
      show (Term.poll ~timeout:1.0 t);
      Term.stop t);
  [%expect {|
    split
      release Up
    esc held
      press Escape
    |}]

let%expect_test "the size" =
  with_pty (fun pty ->
      let t = start ~kitty:Off pty in
      wrote pty;
      Pty.send pty "\027[30;100R";
      show (Term.poll ~timeout:0.05 t);
      let r, c = Term.size t in
      Printf.printf "%dx%d\n" r c;
      Term.stop t);
  [%expect {|
    wrote "\027[?1049h\0277\027[9999;9999H\027[6n\0278"
    30x100
    |}]

(* the child enters the terminal on the slave; [after] ends it *)
let child ?(raw = false) scenario ~after =
  with_pty (fun pty ->
      let exe = Filename.concat (Sys.getcwd ()) "term_child.exe" in
      let pid = Unix.create_process exe [| exe; scenario |] pty.slave pty.slave pty.slave in
      let rec until_ready seen tries =
        let seen = seen ^ Pty.drain ~wait:0.2 pty in
        if
          tries = 0
          || (String.length seen >= 5 && String.sub seen (String.length seen - 5) 5 = "ready")
        then seen
        else until_ready seen (tries - 1)
      in
      let seen = until_ready "" 50 in
      if raw then Printf.printf "entered: raw %b\n" (not (Pty.cooked pty));
      Printf.printf "start: %S\n" seen;
      after pid;
      let _, status = Unix.waitpid [] pid in
      (match status with
      | WEXITED n -> Printf.printf "exited %d\n" n
      | WSIGNALED s ->
          Printf.printf "signal %s\n"
            (if s = Sys.sigint then "INT"
             else if s = Sys.sigterm then "TERM"
             else if s = Sys.sighup then "HUP"
             else "other")
      | WSTOPPED _ -> print_endline "stopped");
      Printf.printf "restored: %b\n" (Pty.cooked pty);
      Printf.printf "end: %S\n" (Pty.drain pty))

let%expect_test "restored after a signal" =
  List.iter
    (fun (name, s) ->
      print_endline name;
      child ~raw:true "wait" ~after:(fun pid -> Unix.kill pid s))
    [ ("SIGINT", Sys.sigint); ("SIGTERM", Sys.sigterm); ("SIGHUP", Sys.sighup) ];
  [%expect
    {|
    SIGINT
    entered: raw true
    start: "\027[?1049h\027[>31u\0277\027[9999;9999H\027[6n\0278ready"
    signal INT
    restored: true
    end: "\027[<u\027[?25h\027[0m\027[?1049l"
    SIGTERM
    entered: raw true
    start: "\027[?1049h\027[>31u\0277\027[9999;9999H\027[6n\0278ready"
    signal TERM
    restored: true
    end: "\027[<u\027[?25h\027[0m\027[?1049l"
    SIGHUP
    entered: raw true
    start: "\027[?1049h\027[>31u\0277\027[9999;9999H\027[6n\0278ready"
    signal HUP
    restored: true
    end: "\027[<u\027[?25h\027[0m\027[?1049l"
    |}]

let%expect_test "restored on exit and on an exception" =
  List.iter
    (fun s ->
      print_endline s;
      child s ~after:ignore)
    [ "exit"; "exn"; "run" ];
  [%expect
    {|
    exit
    start: "\027[?1049h\027[>31u\0277\027[9999;9999H\027[6n\0278ready\027[<u\027[?25h\027[0m\027[?1049l"
    exited 0
    restored: true
    end: ""
    exn
    start: "\027[?1049h\027[>31u\0277\027[9999;9999H\027[6n\0278ready\027[<u\027[?25h\027[0m\027[?1049lFatal error: exception Failure(\"boom\")\r\n"
    exited 2
    restored: true
    end: ""
    run
    start: "\027[?1049h\027[>31u\0277\027[9999;9999H\027[6n\0278ready\027[<u\027[?25h\027[0m\027[?1049l"
    exited 3
    restored: true
    end: ""
    |}]
