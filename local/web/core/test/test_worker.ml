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

(* the debugger's tests say the state and the tier of each status *)
let detailed = ref false

let kinds stops =
  String.concat "+"
    (List.filter_map
       (fun (k, n) -> if Rk86_session.Stop.mem stops k then Some n else None)
       [
         (Rk86_session.Stop.Watched_fetch, "watched");
         (Ppi_read, "ppi");
         (Accepted_fetch, "fetch");
         (Break, "break");
         (Tick, "tick");
         (Frame, "frame");
       ])

let report : Protocol.stop_report -> string = function
  | Target s -> "target " ^ kinds s
  | Interrupted { target; by } ->
      let t =
        match target with
        | Some Tstate -> "tstate"
        | Some Instr -> "instr"
        | Some Frame -> "frame"
        | None -> "run"
      in
      Printf.sprintf "interrupted %s by %s" t (kinds by)
  | Exhausted { budget } -> Printf.sprintf "exhausted %d" budget
  | Paused -> "paused"

let pc_of = ref None
let last_debug = ref ([], [])

(* the lines of the pane's last state: the address and the mnemonic of each instruction (a trail line is
   the address, the bytes and the text, apart by two spaces), and how many events each source has *)
let pane_lines () =
  let trail, events = !last_debug in
  let rec mnemonic gaps = function
    | "" :: rest -> (
        match (gaps, rest) with 1, t :: _ -> t | 1, [] -> "?" | _ -> mnemonic (gaps + 1) rest)
    | _ :: rest -> mnemonic gaps rest
    | [] -> "?"
  in
  List.iter
    (fun l ->
      Printf.printf "trail %s %s\n" (String.sub l 0 4) (mnemonic 0 (String.split_on_char ' ' l)))
    trail;
  let sources = List.map (fun l -> List.hd (String.split_on_char ' ' l)) events in
  Printf.printf "events %s\n"
    (String.concat ", "
       (List.map
          (fun s -> Printf.sprintf "%s %d" s (List.length (List.filter (( = ) s) sources)))
          (List.sort_uniq compare sources)))

let show : Protocol.from_worker -> unit = function
  | Ready { version; build; backend } -> Printf.printf "ready %s %s %s\n" version build backend
  | Ack { id } -> Printf.printf "ack %d\n" id
  | Frame _ -> incr frames
  | Status { cycle; policy; state; tier; _ } when !detailed ->
      let state =
        match state with
        | `Running -> "running"
        | `Paused -> "paused"
        | `Stepping -> "stepping"
        | `Failed -> "failed"
      in
      ignore policy;
      Printf.printf "status %s %s %s\n" (Clock.to_string cycle) state
        (match tier with Full -> "full" | Console -> "console")
  | Status { cycle; policy; _ } ->
      Printf.printf "status %s %s\n" (Clock.to_string cycle)
        (match policy with Monitor -> "monitor" | Game -> "game")
  | Debug_state { snapshot; trail; events; report = r; clock } ->
      let snap =
        match snapshot with
        | None -> "no snapshot"
        | Some s ->
            pc_of := Some s.pc;
            Printf.sprintf "pc %04X raw %s epoch %d at %s" s.pc
              (match s.raw_pc with Some p -> Printf.sprintf "%04X" p | None -> "-")
              s.epoch (Clock.to_string s.cycle)
      in
      Printf.printf "debug %s: %s; %d in the trail, %d events; %s\n" (Clock.to_string clock) snap
        (List.length trail) (List.length events)
        (match r with Some r -> report r | None -> "no report");
      last_debug := (trail, events)
  | Mem_data { addr; view; bytes; tags } ->
      let cell i =
        match Bytes.get tags i with
        | '\000' -> Printf.sprintf "%02X" (Char.code (Bytes.get bytes i))
        | '\001' -> "IO"
        | _ -> "--"
      in
      Printf.printf "mem %04X %s: %s\n" addr
        (match view with Physical -> "physical" | Cpu -> "cpu")
        (String.concat " " (List.init (Bytes.length tags) cell))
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
    ready rk86-web/2 0123abc test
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
    ready rk86-web/2 0123abc test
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
    ready rk86-web/2 0123abc test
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

(* turns until the machine holds still, or [n] have run *)
let settle ?(n = 200) () =
  let n = ref n in
  while !n > 0 && not (Queue.is_empty deferred) do
    decr n;
    (Queue.take deferred) ();
    flush ()
  done

let%expect_test "the debugger" =
  site := files;
  Queue.clear deferred;
  detailed := true;
  let w = Worker.create () in
  send w (Hello { version = Protocol.version });
  turns 1;
  send w (Mem { addr = 0x7fff; len = 2; view = Physical });
  send w (Debug true);
  send w (Set_policy Game);
  send w (Blur { id = 1 });
  settle ();
  pane_lines ();
  [%expect
    {|
    ready rk86-web/2 0123abc test
    status 0 running console
    glyphs of the font
    mem 7FFF physical: 00 --
    status 160000 stepping full
    ack 1
    status 160105 paused full
    debug 160105: pc FAE4 raw FAE5 epoch 0 at 160104; 1 in the trail, 8 events; target fetch
    trail FAE2 ani
    events CPU 4, bus 4
    |}];
  send w (Mem { addr = 0x7fff; len = 2; view = Physical });
  send w (Mem { addr = 0x7fff; len = 2; view = Cpu });
  send w (Mem { addr = 0xf800; len = 2; view = Physical });
  send w (Step { kind = Instr; budget = None });
  settle ();
  send w (Step { kind = Tstate; budget = None });
  settle ();
  send w (Step { kind = Frame; budget = Some 100 });
  settle ();
  [%expect
    {|
    mem 7FFF physical: 00 --
    mem 7FFF cpu: 00 IO
    mem F800 physical: -- --
    status 160105 stepping full
    status 160195 paused full
    debug 160195: pc FAE1 raw FAE2 epoch 0 at 160194; 2 in the trail, 13 events; target fetch
    status 160195 stepping full
    status 160204 paused full
    debug 160204: pc FAE1 raw FAE2 epoch 0 at 160194; 2 in the trail, 13 events; target tick
    status 160204 stepping full
    status 160304 paused full
    debug 160304: pc FAE2 raw FAE3 epoch 0 at 160257; 3 in the trail, 13 events; exhausted 100
    |}];
  send w (Step { kind = Instr; budget = None });
  settle ();
  let pc = Option.get !pc_of in
  send w (Break { addr = pc; on = true });
  send w (Run { budget = Some 100_000 });
  settle ();
  send w (Break { addr = pc; on = false });
  send w (Run { budget = Some 50 });
  settle ();
  send w (Run { budget = None });
  send w Pause;
  settle ();
  [%expect
    {|
    status 160304 stepping full
    status 160321 paused full
    debug 160321: pc FAE4 raw FAE5 epoch 0 at 160320; 4 in the trail, 14 events; target fetch
    status 160321 running full
    status 160537 paused full
    debug 160537: pc FAE4 raw FAE5 epoch 0 at 160536; 7 in the trail, 14 events; interrupted run by break
    status 160537 running full
    status 160587 paused full
    debug 160587: pc FAE4 raw FAE5 epoch 0 at 160536; 7 in the trail, 13 events; exhausted 50
    status 160587 running full
    status 160587 paused full
    debug 160587: pc FAE4 raw FAE5 epoch 0 at 160536; 7 in the trail, 13 events; paused
    |}];
  (* a longer run: the CRTC and the DMA do not push the CPU and the bus out of the 32 lines *)
  send w (Run { budget = Some 400_000 });
  settle ();
  pane_lines ();
  [%expect
    {|
    status 160587 running full
    status 560587 paused full
    debug 560587: pc FDAE raw FDAF epoch 0 at 560388; 16 in the trail, 26 events; exhausted 400000
    trail FDAC dcx
    trail FDAD mov
    trail FDAE ora
    trail FDAF jnz
    trail FDA9 xra
    trail FDAA mov
    trail FDAB dcx
    trail FDAC dcx
    trail FDAD mov
    trail FDAE ora
    trail FDAF jnz
    trail FDA9 xra
    trail FDAA mov
    trail FDAB dcx
    trail FDAC dcx
    trail FDAD mov
    events CPU 6, CRTC 4, DMA 4, PPI 4, bus 8
    |}];
  (* off and on again, in place: the machine goes on, then stops after one instruction *)
  send w (Debug false);
  send w (Run { budget = None });
  send w (Debug true);
  settle ();
  pane_lines ();
  [%expect
    {|
    status 560587 running console
    error the debugger is off
    status 560587 stepping full
    status 561100 paused full
    debug 561100: pc FDA9 raw FDAA epoch 0 at 561099; 1 in the trail, 17 events; target fetch
    trail FDAF jnz
    events CPU 5, DMA 4, bus 8
    |}];
  (* a breakpoint at the first fetch after the switch ends the step in there *)
  send w (Debug false);
  List.iter (fun a -> send w (Break { addr = a; on = true })) [ 0xfda9; 0xfdaa; 0xfdab; 0xfdac ];
  List.iter (fun a -> send w (Break { addr = a; on = true })) [ 0xfdad; 0xfdae; 0xfdaf ];
  turns 1;
  send w (Debug true);
  settle ();
  detailed := false;
  [%expect
    {|
    status 561100 running console
    status 721100 stepping full
    status 721138 paused full
    debug 721138: pc FDA9 raw FDAA epoch 0 at 721137; 0 in the trail, 3 events; target fetch+break
    |}]

(* an engine that cannot tell whether the ROM shadows the low window, with RAM of zeros *)
module Blind = struct
  include Rk86_engine.Cyclesim_engine

  let ram _ = Some (fun _ -> 0)
  let rom _ = Some (fun a -> a land 0xff)
  let shadowed _ = None
end

module Blind_worker = Rk86_web_core.Worker.Make (Blind) (Host)

let%expect_test "memory of an engine that cannot say" =
  Queue.clear deferred;
  let w = Blind_worker.create () in
  Blind_worker.receive w (Protocol.to_worker_wire (Hello { version = Protocol.version }));
  flush ();
  Queue.clear deferred;
  let mem addr len view =
    Blind_worker.receive w (Protocol.to_worker_wire (Mem { addr; len; view }));
    flush ()
  in
  mem 0x0fff 2 Cpu;
  mem 0x0fff 2 Physical;
  mem 0x7fff 2 Cpu;
  mem 0xf7ff 2 Cpu;
  mem 0xf800 2 Physical;
  [%expect
    {|
    ready rk86-web/2 0123abc test
    status 0 monitor
    glyphs of the font
    mem 0FFF cpu: -- 00
    mem 0FFF physical: 00 00
    mem 7FFF cpu: 00 IO
    mem F7FF cpu: FF 00
    mem F800 physical: 00 01
    |}]

(* a machine that never reads its keyboard *)
module Deaf = struct
  module Samples = Rk86_stream.Samples

  type t = { mutable header : Samples.header; writer : Samples.Writer.t; mutable cycle : Clock.t }

  let create ~tier ?(watch = []) ?images:_ ~image:_ () =
    let header = Samples.header ~tier ~watch in
    { header; writer = Samples.Writer.create header; cycle = Clock.zero }

  let header t = t.header
  let header_bytes t = Samples.Writer.header t.writer
  let apply _ _ = ()

  let set_tier t tier =
    t.header <- Samples.header ~tier ~watch:t.header.watch;
    Samples.Writer.set_header t.writer t.header

  let run t ~clocks ?stop:_ () =
    t.cycle <- Clock.add_int t.cycle clocks;
    Samples.Writer.finish t.writer ~end_:t.cycle

  let hits _ = Rk86_session.Stop.none
  let set_break _ _ _ = ()
  let cycle t = t.cycle
  let ram _ = None
  let rom _ = None
  let shadowed _ = None
  let close _ = ()
end

module Deaf_worker = Rk86_web_core.Worker.Make (Deaf) (Host)

let%expect_test "a held key the guest does not read stays down" =
  Queue.clear deferred;
  let w = Deaf_worker.create () in
  let send m =
    Deaf_worker.receive w (Protocol.to_worker_wire m);
    Queue.clear posted
  in
  send (Hello { version = Protocol.version });
  send (Set_policy Game);
  let key down =
    send (Key { id = 1; down; code = "KeyD"; key = "d"; shift = false; ctrl = false })
  in
  key true;
  (* the slice grows as the rounds take no time: far past the 100 ms of the bound *)
  turns 100;
  let export () =
    Deaf_worker.receive w (Protocol.to_worker_wire (Export { id = 2 }));
    Queue.iter
      (function
        | Protocol.Bundle { bytes; _ } ->
            let files = Result.get_ok (Tar.read (Bytes.to_string bytes)) in
            List.iter
              (fun l -> if String.split_on_char ' ' l |> List.mem "keys" then print_endline l)
              (String.split_on_char '\n' (List.assoc "session.log" files))
        | _ -> ())
      posted;
    Queue.clear posted
  in
  export ();
  [%expect {|
    status 160000 game
    160000 keys 0000001000000000 0
    |}]

(* RAM to read, and never a fetch: a CPU that has halted *)
module Halted = struct
  include Deaf

  let ram _ = Some (fun _ -> 0)
end

module Halted_worker = Rk86_web_core.Worker.Make (Halted) (Host)

let%expect_test "no instruction within the budget" =
  Queue.clear deferred;
  detailed := true;
  let w = Halted_worker.create () in
  let send m =
    Halted_worker.receive w (Protocol.to_worker_wire m);
    flush ()
  in
  send (Hello { version = Protocol.version });
  send (Debug true);
  settle ();
  detailed := false;
  [%expect
    {|
    ready rk86-web/2 0123abc test
    status 0 running console
    glyphs of the font
    status 0 stepping full
    status 16000000 paused full
    debug 16000000: no snapshot; 0 in the trail, 0 events; exhausted 16000000
    |}]

let%expect_test "an engine whose tier cannot be switched" =
  Queue.clear deferred;
  detailed := true;
  let w = Deaf_worker.create () in
  let send m =
    Deaf_worker.receive w (Protocol.to_worker_wire m);
    flush ()
  in
  send (Hello { version = Protocol.version });
  turns 1;
  send (Debug true);
  turns 1;
  detailed := false;
  [%expect
    {|
    ready rk86-web/2 0123abc test
    status 0 running console
    glyphs of the font
    error switching the tier: the engine cannot read its RAM
    status 160000 running console
    |}]

(* an engine that traps on the run after the next [!fuse] *)
let fuse = ref max_int

module Faulty = struct
  include Rk86_engine.Cyclesim_engine

  let run t ~clocks ?stop () =
    if !fuse = 0 then failwith "a trap";
    decr fuse;
    run t ~clocks ?stop ()

  let ram t = if !fuse = 0 then failwith "a trap" else ram t
end

module Faulty_worker = Rk86_web_core.Worker.Make (Faulty) (Host)

(* what the worker says but for frames and the pane *)
let briefly () =
  Queue.iter
    (function
      | Protocol.Debug_state _ | Glyphs _ | Frame _ -> ()
      | Bundle { bytes; _ } ->
          let files = Result.get_ok (Tar.read (Bytes.to_string bytes)) in
          Printf.printf "bundle of %d files\n" (List.length files)
      | m -> show m)
    posted;
  Queue.clear posted

let%expect_test "an engine that fails" =
  detailed := true;
  let fails what before =
    Printf.printf "-- %s\n" what;
    Queue.clear deferred;
    fuse := max_int;
    let w = Faulty_worker.create () in
    let send m =
      Faulty_worker.receive w (Protocol.to_worker_wire m);
      briefly ()
    in
    let rec settle n =
      if n > 0 && not (Queue.is_empty deferred) then begin
        (Queue.take deferred) ();
        briefly ();
        settle (n - 1)
      end
    in
    Faulty_worker.receive w (Protocol.to_worker_wire (Hello { version = Protocol.version }));
    Queue.clear posted;
    before send settle;
    settle 20;
    Printf.printf "%d turns wait\n" (Queue.length deferred);
    send
  in
  let send = fails "live" (fun _ _ -> fuse := 2) in
  send (Reset { id = 1 });
  send (Key { id = 2; down = true; code = "KeyA"; key = "a"; shift = false; ctrl = false });
  send (Debug true);
  send Pause;
  send (Export { id = 3 });
  Printf.printf "%d turns wait\n" (Queue.length deferred);
  let debugging send settle =
    send (Protocol.Debug true);
    settle 200;
    fuse := 0
  in
  let send =
    fails "running" (fun send settle ->
        debugging send settle;
        send (Run { budget = None }))
  in
  send (Export { id = 1 });
  let send =
    fails "stepping" (fun send settle ->
        debugging send settle;
        send (Step { kind = Frame; budget = None }))
  in
  send (Export { id = 1 });
  let send =
    fails "a command" (fun send _ ->
        fuse := 0;
        send (Mem { addr = 0; len = 1; view = Cpu }))
  in
  send (Export { id = 1 });
  detailed := false;
  [%expect
    {|
    -- live
    error the machine stopped: Failure("a trap")
    status 320000 failed console
    0 turns wait
    error the machine has stopped: Reset starts it again
    error the machine has stopped: Reset starts it again
    error the machine has stopped: Reset starts it again
    error the machine has stopped: Reset starts it again
    ack 3
    bundle of 2 files
    0 turns wait
    -- running
    status 0 stepping full
    status 130 paused full
    status 130 running full
    error the machine stopped: Failure("a trap")
    status 130 failed full
    0 turns wait
    ack 1
    bundle of 2 files
    -- stepping
    status 0 stepping full
    status 130 paused full
    status 130 stepping full
    error the machine stopped: Failure("a trap")
    status 130 failed full
    0 turns wait
    ack 1
    bundle of 2 files
    -- a command
    error the machine stopped: Failure("a trap")
    status 0 failed console
    0 turns wait
    ack 1
    bundle of 2 files
    |}]

(* the same messages to a worker of each kind of round: what it posts, and the rounds it counted *)
let%expect_test "general and live rounds" =
  site := files;
  Queue.clear deferred;
  let run ?live () =
    let general = ref 0 and lives = ref 0 in
    let on_round ~live = incr (if live then lives else general) in
    let w = Worker.create ?live ~on_round () in
    let sent = ref [] in
    let keep () =
      Queue.iter (fun m -> sent := m :: !sent) posted;
      Queue.clear posted
    in
    let send m =
      Worker.receive w (Protocol.to_worker_wire m);
      keep ()
    in
    let turns n =
      for _ = 1 to n do
        (Queue.take deferred) ();
        keep ()
      done
    in
    send (Hello { version = Protocol.version });
    send (Type { id = 1; text = "D" });
    turns 20;
    (* the debugger's rounds are not counted *)
    send (Debug true);
    while not (Queue.is_empty deferred) do
      turns 1
    done;
    send (Debug false);
    turns 5;
    send (Reset { id = 2 });
    turns 5;
    send (Export { id = 3 });
    Queue.clear deferred;
    Printf.printf "%d general rounds, %d live\n" !general !lives;
    List.rev !sent
  in
  let general = run ~live:false () and live = run ~live:true () in
  let kept = run () in
  let count = function Protocol.Frame _ -> true | _ -> false in
  Printf.printf "%d messages, %d of them frames; equal: %b %b\n" (List.length general)
    (List.length (List.filter count general))
    (general = live) (general = kept);
  [%expect
    {|
    30 general rounds, 0 live
    0 general rounds, 30 live
    0 general rounds, 30 live
    19 messages, 7 of them frames; equal: true true
    |}]
