module Clock = Rk86_clock
module Protocol = Rk86_web_core.Protocol
module Tar = Rk86_web_core.Tar
module Wire = Rk86_web_core.Wire

let deferred : (unit -> unit) Queue.t = Queue.create ()
let posted : Protocol.from_worker Queue.t = Queue.create ()
let read path = In_channel.with_open_bin path In_channel.input_all
let games = "../../../../thirdparty/emu80v4/dist/rk86/sdcard/GAMES/"

(* the files of the site *)
let files = function
  | "roms/sgr.bin" -> Ok Rk86.Roms.font
  | "tapes/TETRIS1.RK" -> Ok (read (games ^ "TETRIS1.RK"))
  | name -> Error ("no " ^ name)

let site = ref files

module Host = struct
  let backend = "test"
  let build = "0123abc"
  let now_ms () = 0.
  let post w = Queue.add (Result.get_ok (Protocol.from_worker_of_wire w)) posted
  let defer _ f = Queue.add f deferred
  let fetch name k = k (!site name)
end

module Worker = Rk86_web_core.Worker.Make (Rk86_engine.Cyclesim_engine) (Host)

let frames = ref 0

let show : Protocol.from_worker -> unit = function
  | Ready { version; build; backend } -> Printf.printf "ready %s %s %s\n" version build backend
  | Ack { id; _ } -> Printf.printf "ack %d\n" id
  | Frame _ -> incr frames
  | Status { cycle; policy; _ } ->
      Printf.printf "status %s %s\n" (Clock.to_string cycle)
        (match policy with Monitor -> "monitor" | Game -> "game")
  | Glyphs (Font _) -> print_endline "glyphs of the font"
  | Glyphs (Unicode _) -> print_endline "glyphs of Unicode"
  | Note text -> Printf.printf "note %s\n" text
  | Bundle { name; bytes } ->
      let files = Result.get_ok (Tar.read (Bytes.to_string bytes)) in
      Printf.printf "bundle %s: %d files\n%s" name (List.length files)
        (List.assoc "session.log" files)
  | Error text -> Printf.printf "error %s\n" text

let flush () =
  Queue.iter show posted;
  Queue.clear posted

let send worker m =
  Worker.receive worker (Protocol.to_worker_wire m);
  flush ()

let turns n =
  for _ = 1 to n do
    (Queue.take deferred) ();
    flush ()
  done

let%expect_test "messages, rounds and an export" =
  let w = Worker.create () in
  send w (Blur { id = 1 });
  Worker.receive w (Wire.String "hello");
  send w (Hello { version = "rk86-web/0" });
  send w (Hello { version = Protocol.version });
  [%expect
    {|
    error no hello yet
    error no type
    error the page speaks rk86-web/0
    ready rk86-web/1 0123abc test
    status 0 monitor
    glyphs of the font
    |}];
  send w (Hello { version = Protocol.version });
  send w (Set_policy Game);
  send w (Key { id = 2; down = true; code = "KeyD"; key = "d"; shift = false; ctrl = false });
  turns 1;
  send w (Key { id = 3; down = false; code = "KeyD"; key = "d"; shift = false; ctrl = false });
  send w (Key { id = 4; down = true; code = "F12"; key = "F12"; shift = false; ctrl = false });
  turns 1;
  send w (Set_policy Monitor);
  send w (Type { id = 5; text = "a\001" });
  turns 1;
  send w (Load { id = 6; tape = "NONE" });
  send w (Reset { id = 7 });
  turns 3;
  Printf.printf "%d rounds queued, %s frames\n" (Queue.length deferred)
    (if !frames > 0 then "with" else "no");
  send w (Export { id = 8 });
  [%expect
    {|
    error already started
    ack 2
    status 160000 game
    ack 3
    ack 4
    ack 5
    note some characters have no key
    note @432139 D dropped: the key policy changed
    status 432139 monitor
    ack 6
    error no tape NONE
    ack 7
    note @592139 A dropped: reset
    1 rounds queued, with frames
    ack 8
    bundle rk86-session-912139.tar: 2 files
    rk86-session/1
    image e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855
    rom emu80v4 6b19c0d monitor-sha1 8f3d472203e550e9854dd79e1f44628635581ed0 font-sha1 8652787603bee9b4da204745e3b2aa07a4783dfc
    policy monitor
    160000 keys 0000001000000000 0
    432139 keys 0000000000000000 0
    592139 reset
    912139 stop
    |}]

let%expect_test "a font that is not there" =
  (site := fun _ -> Error "404");
  send (Worker.create ()) (Hello { version = Protocol.version });
  [%expect
    {|
    ready rk86-web/1 0123abc test
    status 0 monitor
    note no font: 404
    glyphs of Unicode
    |}]

let%expect_test "a tape" =
  site := files;
  Queue.clear deferred;
  let w = Worker.create () in
  send w (Hello { version = Protocol.version });
  turns 2;
  send w (Load { id = 1; tape = "TETRIS1" });
  send w (Load { id = 2; tape = "XONIX" });
  turns 1;
  send w (Export { id = 3 });
  [%expect
    {|
    ready rk86-web/1 0123abc test
    status 0 monitor
    glyphs of the font
    ack 1
    note loading TETRIS1
    ack 2
    error load XONIX: no tapes/XONIX.RK
    ack 3
    bundle rk86-session-480001.tar: 3 files
    rk86-session/1
    image e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855
    rom emu80v4 6b19c0d monitor-sha1 8f3d472203e550e9854dd79e1f44628635581ed0 font-sha1 8652787603bee9b4da204745e3b2aa07a4783dfc
    policy monitor
    480000 load 6a9e64f41165020c383fca4782eb132822c7d3f44a44272f36af6b484a8b2690 0
    480001 stop
    |}]
