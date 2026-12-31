module Protocol = Rk86_web_core.Protocol
module Wire = Rk86_web_core.Wire
module Clock = Rk86_clock

let past32 = Option.get (Clock.of_string "9007199254740991")

module Stop = Rk86_session.Stop
module Regs = I8080_core.Regs

let snapshot : Rk86_session.Decode.snapshot =
  {
    regs = Regs.of_ints ~a:1 ~b:2 ~c:3 ~d:4 ~e:5 ~h:6 ~l:7 ~f:0x46 ~sp:0x76ff ~pc:0xf800;
    pc = 0xf800;
    raw_pc = Some 0xf801;
    cycle = past32;
    epoch = 2;
  }

let%expect_test "to_worker" =
  let messages : Protocol.to_worker list =
    [
      Hello { version = Protocol.version };
      Key { id = 1; down = true; code = "Digit2"; key = "@"; shift = true; ctrl = false };
      Blur { id = 2 };
      Type { id = 3; text = "D0,3FF\n" };
      Reset { id = 4 };
      Load { id = 5; tape = "TETRIS1" };
      Set_policy Game;
      Speed `Max;
      Speed `Real;
      Export { id = 6 };
      Debug true;
      Debug false;
      Pause;
      Run { budget = None };
      Run { budget = Some 1_000 };
      Step { kind = Tstate; budget = None };
      Step { kind = Instr; budget = Some 9 };
      Step { kind = Frame; budget = Some 2_147_483_647 };
      Break { addr = 0xf800; on = true };
      Break { addr = 0; on = false };
      Mem { addr = 0x7fff; len = 2; view = Physical };
      Mem { addr = 0xff00; len = 256; view = Cpu };
    ]
  in
  List.iter
    (fun m ->
      let w = Protocol.to_worker_wire m in
      print_endline (Wire.show w);
      if Protocol.to_worker_of_wire w <> Ok m then print_endline "not the same message back")
    messages;
  [%expect
    {|
    {type: "hello", version: "rk86-web/1"}
    {type: "key", id: 1, down: true, code: "Digit2", key: "@", shift: true, ctrl: false}
    {type: "blur", id: 2}
    {type: "type", id: 3, text: "D0,3FF\n"}
    {type: "reset", id: 4}
    {type: "load", id: 5, tape: "TETRIS1"}
    {type: "policy", policy: "game"}
    {type: "speed", speed: "max"}
    {type: "speed", speed: "100"}
    {type: "export", id: 6}
    {type: "debug", on: true}
    {type: "debug", on: false}
    {type: "pause"}
    {type: "run", budget: null}
    {type: "run", budget: 1000}
    {type: "step", kind: "tstate", budget: null}
    {type: "step", kind: "instr", budget: 9}
    {type: "step", kind: "frame", budget: 2147483647}
    {type: "break", addr: 63488, on: true}
    {type: "break", addr: 0, on: false}
    {type: "mem", addr: 32767, len: 2, view: "physical"}
    {type: "mem", addr: 65280, len: 256, view: "cpu"}
    |}]

let%expect_test "from_worker" =
  let status state : Protocol.from_worker =
    Status { cycle = past32; rate = 0.5; tier = Console; policy = Monitor; state }
  in
  let messages : Protocol.from_worker list =
    [
      Ready { version = Protocol.version; build = "0123abc"; backend = "jsoo" };
      Ack { id = 7; queued = true };
      Frame
        {
          clock = past32;
          rows = 1;
          columns = 2;
          codes = Bytes.of_string "A\xff";
          attrs = Bytes.of_string "\x00\x0f";
          cursor = Some (0, 1);
        };
      Frame
        {
          clock = Clock.zero;
          rows = 0;
          columns = 0;
          codes = Bytes.empty;
          attrs = Bytes.empty;
          cursor = None;
        };
      status `Running;
      status `Paused;
      status `Stepping;
      status `Failed;
      status (`Switching 0.25);
      Note "a note";
      Bundle { name = "rk86-session-5.tar"; bytes = Bytes.of_string "tar" };
      Debug_state { snapshot = None; trail = []; events = []; report = None; clock = Clock.zero };
      Debug_state
        {
          snapshot = Some snapshot;
          trail = [ "F800  C3 00 F8  JMP 0F800"; "F800  31 FF 76  LXI SP,76FF" ];
          events = [ "an event" ];
          report = Some (Target (Stop.of_list [ Accepted_fetch; Break ]));
          clock = past32;
        };
      Debug_state
        {
          snapshot = Some { snapshot with raw_pc = None; regs = Regs.unknown };
          trail = [];
          events = [];
          report = Some (Interrupted { target = Some Frame; by = Stop.of_list [ Break ] });
          clock = Clock.zero;
        };
      Debug_state
        {
          snapshot = None;
          trail = [];
          events = [];
          report = Some (Interrupted { target = None; by = Stop.of_list [ Break; Tick ] });
          clock = Clock.zero;
        };
      Debug_state
        {
          snapshot = None;
          trail = [];
          events = [];
          report = Some (Exhausted { budget = 9 });
          clock = Clock.zero;
        };
      Debug_state
        { snapshot = None; trail = []; events = []; report = Some Paused; clock = Clock.zero };
      Mem_data
        {
          addr = 0xfff;
          view = Cpu;
          bytes = Bytes.of_string "\xff\x00\x00";
          tags = Bytes.of_string "\x00\x01\x02";
        };
      Protocol.mem_data ~addr:0x7fff ~view:Physical [| Byte 0; Unavailable |];
      Protocol.mem_data ~addr:0x8000 ~view:Cpu [| Io; Byte 255 |];
      Error "no tape";
    ]
  in
  List.iter
    (fun m ->
      let w = Protocol.from_worker_wire m in
      print_endline (Wire.show w);
      if Protocol.from_worker_of_wire w <> Ok m then print_endline "not the same message back")
    messages;
  [%expect
    {|
    {type: "ready", version: "rk86-web/1", build: "0123abc", backend: "jsoo"}
    {type: "ack", id: 7, queued: true}
    {type: "frame", clock: "9007199254740991", rows: 1, columns: 2, codes: <41ff>, attrs: <000f>, cursor: [0, 1]}
    {type: "frame", clock: "0", rows: 0, columns: 0, codes: <>, attrs: <>, cursor: null}
    {type: "status", cycle: "9007199254740991", rate: 0.500, tier: "console", policy: "monitor", state: "running"}
    {type: "status", cycle: "9007199254740991", rate: 0.500, tier: "console", policy: "monitor", state: "paused"}
    {type: "status", cycle: "9007199254740991", rate: 0.500, tier: "console", policy: "monitor", state: "stepping"}
    {type: "status", cycle: "9007199254740991", rate: 0.500, tier: "console", policy: "monitor", state: "failed"}
    {type: "status", cycle: "9007199254740991", rate: 0.500, tier: "console", policy: "monitor", state: "switching", progress: 0.250}
    {type: "note", text: "a note"}
    {type: "bundle", name: "rk86-session-5.tar", bytes: <746172>}
    {type: "debug_state", snapshot: null, trail: [], events: [], report: null, clock: "0"}
    {type: "debug_state", snapshot: {regs: {a: 1, b: 2, c: 3, d: 4, e: 5, h: 6, l: 7, f: 70, sp: 30463, pc: 63488}, pc: 63488, raw_pc: 63489, cycle: "9007199254740991", epoch: 2}, trail: ["F800  C3 00 F8  JMP 0F800", "F800  31 FF 76  LXI SP,76FF"], events: ["an event"], report: {kind: "target", stops: 12}, clock: "9007199254740991"}
    {type: "debug_state", snapshot: {regs: {a: null, b: null, c: null, d: null, e: null, h: null, l: null, f: null, sp: null, pc: null}, pc: 63488, raw_pc: null, cycle: "9007199254740991", epoch: 2}, trail: [], events: [], report: {kind: "interrupted", target: "frame", by: 8}, clock: "0"}
    {type: "debug_state", snapshot: null, trail: [], events: [], report: {kind: "interrupted", target: null, by: 24}, clock: "0"}
    {type: "debug_state", snapshot: null, trail: [], events: [], report: {kind: "exhausted", budget: 9}, clock: "0"}
    {type: "debug_state", snapshot: null, trail: [], events: [], report: {kind: "paused"}, clock: "0"}
    {type: "mem_data", addr: 4095, view: "cpu", bytes: <ff0000>, tags: <000102>}
    {type: "mem_data", addr: 32767, view: "physical", bytes: <0000>, tags: <0002>}
    {type: "mem_data", addr: 32768, view: "cpu", bytes: <00ff>, tags: <0100>}
    {type: "error", text: "no tape"}
    |}]

let%expect_test "glyphs" =
  let message atlas : Protocol.from_worker = Glyphs atlas in
  List.iter
    (fun atlas ->
      let w = Protocol.from_worker_wire (message atlas) in
      (match w with
      | Object fields -> print_endline (String.concat " " (List.map fst fields))
      | _ -> print_endline "no object");
      match Protocol.from_worker_of_wire w with
      | Ok m -> if m <> message atlas then print_endline "not the same message back"
      | Error e -> print_endline e)
    [ Font (Bytes.make 1280 '?'); Rk86_web_core.Glyph_atlas.unicode; Font (Bytes.make 10 '?') ];
  [%expect
    {|
    type width lines underline rows
    type width lines underline chars
    type width lines underline rows
    bad glyphs
    |}]

let%expect_test "refused" =
  let show w =
    match (Protocol.to_worker_of_wire w, Protocol.from_worker_of_wire w) with
    | Error a, Error b -> Printf.printf "%s; %s\n" a b
    | _ -> print_endline "taken"
  in
  let message kind fields = Wire.Object (("type", String kind) :: fields) in
  show Null;
  show (message "nothing" []);
  show (message "reset" []);
  show (message "reset" [ ("id", String "1") ]);
  show (message "reset" [ ("id", Float 1.5) ]);
  show (message "policy" [ ("policy", String "both") ]);
  show (message "status" [ ("cycle", String "1.5"); ("rate", Int 1); ("tier", String "full") ]);
  show
    (message "frame"
       [
         ("clock", String "1");
         ("rows", Int 1);
         ("columns", Int 2);
         ("codes", Bytes (Bytes.make 1 ' '));
         ("attrs", Bytes (Bytes.make 2 ' '));
         ("cursor", Null);
       ]);
  (* a JavaScript number may arrive as a float *)
  print_endline
    (match Protocol.to_worker_of_wire (message "reset" [ ("id", Float 3.) ]) with
    | Ok (Reset { id }) -> string_of_int id
    | _ -> "refused");
  [%expect
    {|
    no type; no type
    unknown message nothing; unknown message nothing
    no id; unknown message reset
    bad id; unknown message reset
    bad id; unknown message reset
    bad policy; unknown message policy
    unknown message status; bad cycle
    unknown message frame; bad cell count
    3
    |}]

let%expect_test "memory cells" =
  let cells : Rk86_console_core.Loop.mem_byte array = [| Byte 0; Io; Unavailable; Byte 255 |] in
  (match Protocol.mem_data ~addr:0x7ffe ~view:Physical cells with
  | Mem_data { bytes; tags; addr; _ } ->
      Printf.printf "%04x %s %s\n" addr (Wire.show (Bytes bytes)) (Wire.show (Bytes tags));
      print_endline
        (if Protocol.mem_bytes ~bytes ~tags = cells then "the same cells" else "different")
  | _ -> print_endline "not memory");
  [%expect {|
    7ffe <000000ff> <00010200>
    the same cells
    |}];
  let data fields = Wire.Object (("type", String "mem_data") :: fields) in
  let bytes n = Wire.Bytes (Bytes.make n '\000') in
  let attempt what w =
    Printf.printf "%s: %s\n" what
      (match Protocol.from_worker_of_wire w with Ok _ -> "taken" | Error e -> e)
  in
  let ok =
    [ ("addr", Wire.Int 0); ("view", String "cpu"); ("bytes", bytes 2); ("tags", bytes 2) ]
  in
  let with_ name v = List.map (fun (k, x) -> if k = name then (k, v) else (k, x)) ok in
  attempt "good" (data ok);
  attempt "tag 3" (data (with_ "tags" (Bytes (Bytes.of_string "\000\003"))));
  attempt "short tags" (data (with_ "tags" (bytes 1)));
  attempt "long tags" (data (with_ "tags" (bytes 3)));
  attempt "past the end" (data (with_ "addr" (Int 0xffff)));
  attempt "negative" (data (with_ "addr" (Int (-1))));
  attempt "no view" (data (with_ "view" (String "both")));
  [%expect
    {|
    good: taken
    tag 3: bad tag
    short tags: bad length
    long tags: bad length
    past the end: bad range
    negative: bad range
    no view: bad view
    |}]

let%expect_test "refused debug messages" =
  let message kind fields = Wire.Object (("type", String kind) :: fields) in
  let show w =
    match Protocol.to_worker_of_wire w with
    | Ok _ -> print_endline "taken"
    | Error e -> print_endline e
  in
  show (message "debug" []);
  show (message "run" [ ("budget", Int 0) ]);
  show (message "run" [ ("budget", String "9") ]);
  show (message "run" []);
  show (message "step" [ ("kind", String "line") ]);
  show (message "step" [ ("kind", String "frame"); ("budget", Int (-1)) ]);
  show (message "break" [ ("addr", Int 0x10000); ("on", Bool true) ]);
  show (message "break" [ ("addr", Int (-1)); ("on", Bool true) ]);
  show (message "break" [ ("addr", Int 1) ]);
  show (message "mem" [ ("addr", Int 0xffff); ("len", Int 2); ("view", String "cpu") ]);
  show (message "mem" [ ("addr", Int 0); ("len", Int 0); ("view", String "cpu") ]);
  show (message "mem" [ ("addr", Int 0); ("len", Int 1); ("view", String "bus") ]);
  [%expect
    {|
    no on
    bad budget
    bad budget
    taken
    bad kind
    bad budget
    bad addr
    bad addr
    no on
    bad range
    bad range
    bad view
    |}]
