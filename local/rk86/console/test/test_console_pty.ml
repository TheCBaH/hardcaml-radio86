(* The console binary on a pseudo-terminal that the test plays: it draws the machine, types a key to the
   monitor, and leaves with Ctrl-] q, restoring the terminal. The run is Cyclesim's, a minute or so. *)
module Pty = Rk86_console_term_test.Pty

let binary = "../../../bin/rk86_console.exe"

let wait_for pty ~seconds seen pred =
  let deadline = Unix.gettimeofday () +. seconds in
  let acc = Buffer.create 4096 in
  Buffer.add_string acc seen;
  while (not (pred (Buffer.contents acc))) && Unix.gettimeofday () < deadline do
    Buffer.add_string acc (Pty.drain ~wait:0.2 pty)
  done;
  Buffer.contents acc

let contains s sub =
  let n = String.length sub in
  let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in
  go 0

let%expect_test "the console on a terminal" =
  let root = Filename.concat (Sys.getcwd ()) "console_out" in
  Unix.putenv "RK86_OUT" root;
  let pty = Pty.create () in
  let pid =
    Unix.create_process binary
      [| binary; "--kitty"; "off"; "--record"; "pty"; "--measure" |]
      pty.slave pty.slave pty.slave
  in
  let out = wait_for pty ~seconds:10. "" (fun s -> contains s "\027[?1049h") in
  Printf.printf "alternate screen: %b\n" (contains out "\027[?1049h");
  Printf.printf "raw: %b\n" (not (Pty.cooked pty));
  Pty.send pty "\027[40;100R";
  let out = wait_for pty ~seconds:150. out (fun s -> contains s "\027[5;9H-->") in
  Printf.printf "the prompt is drawn: %b\n" (contains out "\027[5;9H-->");
  let mark = String.length out in
  Pty.send pty "A";
  let typed s = contains (String.sub s mark (String.length s - mark)) "\027[0mA" in
  let out = wait_for pty ~seconds:90. out typed in
  Printf.printf "the key reaches the screen: %b\n" (typed out);
  Pty.send pty "\029q";
  let out = wait_for pty ~seconds:30. out (fun s -> contains s "\027[?1049l") in
  Printf.printf "alternate screen left: %b\n" (contains out "\027[?1049l");
  let _, status = Unix.waitpid [] pid in
  Printf.printf "exit: %b\n" (status = WEXITED 0);
  Printf.printf "restored: %b\n" (Pty.cooked pty);
  Pty.close pty;
  let session = Filename.concat root "rk86/private/sessions/pty/session.log" in
  (match Rk86_engine.Session.parse (In_channel.with_open_bin session In_channel.input_all) with
  | Ok s ->
      let keys =
        List.length
          (List.filter
             (fun (l : Rk86_engine.Session.line) ->
               match l.action with Keys _ -> true | _ -> false)
             s.lines)
      in
      Printf.printf "session saved: a press and a release: %b\n" (keys = 2)
  | Error m -> Printf.printf "session: %s\n" m);
  let summary = Filename.concat root "rk86/summary/console_loop_cyclesim.json" in
  Printf.printf "summary: %b\n"
    (match Rk86_summary.of_string (In_channel.with_open_bin summary In_channel.input_all) with
    | Some s -> s.case = "console_loop_cyclesim"
    | None -> false);
  [%expect
    {|
    alternate screen: true
    raw: true
    the prompt is drawn: true
    the key reaches the screen: true
    alternate screen left: true
    exit: true
    restored: true
    session saved: a press and a release: true
    summary: true
    |}]
