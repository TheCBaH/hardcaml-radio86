module Protocol = Rk86_web_core.Protocol
module Wire = Rk86_web_core.Wire
module Clock = Rk86_clock

let past32 = Option.get (Clock.of_string "9007199254740991")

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
      status (`Switching 0.25);
      Note "a note";
      Bundle { name = "rk86-session-5.tar"; bytes = Bytes.of_string "tar" };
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
    {type: "status", cycle: "9007199254740991", rate: 0.500, tier: "console", policy: "monitor", state: "switching", progress: 0.250}
    {type: "note", text: "a note"}
    {type: "bundle", name: "rk86-session-5.tar", bytes: <746172>}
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
