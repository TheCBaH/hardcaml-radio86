(* Host keyboard events through the holder table into the injector, on synthetic guest events. *)
module Clock = Rk86_clock
module Events = Rk86_stream.Events
module Samples = Rk86_stream.Samples
module Session = Rk86_session.Session
module Inject = Rk86_console_core.Inject
module Web_keys = Rk86_web_core.Web_keys
module Keys = Rk86_spec.Keys

let names (keys, mods) =
  let down =
    List.filter_map
      (fun n ->
        if Int64.logand keys (Int64.shift_left 1L n) <> 0L then Some Keys.matrix.(n / 8).(n mod 8)
        else None)
      (List.init 64 Fun.id)
  and mods = List.filteri (fun m _ -> mods land (1 lsl m) <> 0) (Array.to_list Keys.modifiers) in
  match down @ mods with [] -> "none" | l -> String.concat "+" l

(* a host keyboard over an injector stepped by boundaries *)
type s = { mutable web : Web_keys.t; mutable inj : Inject.t; mutable now : int }

let step s ?(events = []) requests =
  s.now <- s.now + 100;
  let inj, out = Inject.step s.inj ~now:(Clock.of_int s.now) ~events ~requests in
  s.inj <- inj;
  List.iter
    (function
      | Session.Keys { keys; modifiers } -> Printf.printf "  keys %s\n" (names (keys, modifiers))
      | _ -> ())
    out.actions

let apply s (web, requests) =
  s.web <- web;
  requests

(* the requests of a keydown, as the worker makes them *)
let keydown ?(key = "") ?(ctrl = false) s code =
  match Web_keys.map ~code ~key ~ctrl with
  | Some (physical, monitor) -> apply s (Web_keys.down s.web ~code ~physical ~monitor)
  | None -> []

let keyup s code = apply s (Web_keys.up s.web ~code)
let blur s = apply s (Web_keys.blur s.web)

(* after RESET, in [policy] *)
let start policy =
  let s = { web = Web_keys.empty; inj = Inject.create (); now = 0 } in
  step s
    ~events:
      [
        Bus (Rk86_stream.Commits.Reset { cycle = Clock.zero; epoch = 1 });
        Reset_release { cycle = Clock.of_int 4 };
      ]
    [ Inject.Policy policy ];
  s

let read ~port ~pa ~data cycle =
  Events.Ppi
    {
      cycle = Clock.of_int cycle;
      write = false;
      port = Some port;
      data = Some data;
      pa = Some pa;
      pb = None;
      pc = None;
    }

(* the guest reads every held key of the matrix and every held modifier *)
let see s =
  let keys, mods = Inject.sent s.inj in
  let at = s.now + 50 in
  step s
    ~events:
      (List.filter_map
         (fun n ->
           if Int64.logand keys (Int64.shift_left 1L n) <> 0L then
             Some (read ~port:1 ~pa:0 ~data:(0xff lxor (1 lsl (n mod 8))) at)
           else None)
         (List.init 64 Fun.id)
      @ [ read ~port:2 ~pa:0 ~data:(0xff lxor (mods lsl 5)) at ])
    []

let held s = Printf.printf "down: %s\n" (names (Inject.sent s.inj))

let asked requests =
  List.iter
    (function
      | Inject.Down { physical; _ } -> Printf.printf "down %s\n" (Inject.name physical)
      | Up k -> Printf.printf "up %s\n" (Inject.name k)
      | Repeat k -> Printf.printf "repeat %s\n" (Inject.name k)
      | _ -> ())
    requests

let%expect_test "every_host_key_is_a_key_of_the_machine" =
  List.iter
    (fun (code, name) ->
      if Rk86.Keyboard.find name = None then Printf.printf "%s: no key %s\n" code name;
      ignore (Inject.key name))
    Rk86_spec.Host_keys.table;
  let codes = List.map fst Rk86_spec.Host_keys.table in
  Printf.printf "%d codes, %d distinct\n" (List.length codes)
    (List.length (List.sort_uniq compare codes));
  [%expect {| 70 codes, 70 distinct |}]

let%expect_test "what_an_event_stands_for" =
  List.iter
    (fun (code, key, ctrl) ->
      Printf.printf "%s %S%s: " code key (if ctrl then " ctrl" else "");
      match Web_keys.map ~code ~key ~ctrl with
      | Some (p, m) ->
          Printf.printf "%s, monitor %s\n" (Inject.name p)
            (Option.fold m ~none:"-" ~some:Inject.name)
      | None -> print_endline "no key")
    [
      ("KeyA", "a", false);
      ("KeyA", "A", false);
      ("Digit2", "2", false);
      ("Digit2", "@", false);
      ("Digit8", "*", false);
      ("Semicolon", ":", false);
      ("KeyC", "c", true);
      ("KeyJ", "j", true);
      ("Space", " ", false);
      ("Enter", "Enter", false);
      ("PageUp", "PageUp", false);
      ("F6", "F6", false);
      ("ShiftLeft", "Shift", false);
      ("ControlRight", "Control", true);
      ("KeyF", "\xd0\xb0", false);
      ("F12", "F12", false);
    ];
  [%expect
    {|
    KeyA "a": A, monitor A
    KeyA "A": A, monitor A
    Digit2 "2": 2, monitor 2
    Digit2 "@": 2, monitor @
    Digit8 "*": 8, monitor shift+:
    Semicolon ":": ;, monitor :
    KeyC "c" ctrl: C, monitor ctrl+C
    KeyJ "j" ctrl: J, monitor lf
    Space " ": space, monitor space
    Enter "Enter": enter, monitor enter
    PageUp "PageUp": clear, monitor clear
    F6 "F6": ruslat, monitor ruslat
    ShiftLeft "Shift": shift, monitor -
    ControlRight "Control" ctrl: ctrl, monitor -
    KeyF "\208\176": F, monitor -
    F12 "F12": no key
    |}]

let%expect_test "shift_and_a_key_in_both_release_orders" =
  let s = start Game in
  let chord () =
    step s (keydown s "ShiftLeft");
    step s (keydown s "KeyA" ~key:"A");
    see s
  in
  chord ();
  (* the key event has changed by then: the code alone counts *)
  step s (keyup s "ShiftLeft");
  step s (keyup s "KeyA");
  chord ();
  step s (keyup s "KeyA");
  step s (keyup s "ShiftLeft");
  [%expect
    {|
    keys shift
    keys A+shift
    keys A
    keys none
    keys shift
    keys A+shift
    keys shift
    keys none
    |}]

let%expect_test "repeats_and_blur" =
  let s = start Game in
  step s (keydown s "KeyA" ~key:"a");
  step s (keydown s "KeyA" ~key:"a");
  see s;
  step s (keydown s "KeyA" ~key:"a");
  held s;
  step s (blur s);
  held s;
  (* its release came while the window was away *)
  step s (keyup s "KeyA");
  [%expect {|
      keys A
    down: A
      keys none
    down: none
    |}]

let%expect_test "a_held_key_comes_back_after_reset_and_policy" =
  let s = start Game in
  let repeat () = step s (keydown s "KeyA" ~key:"a") in
  repeat ();
  see s;
  step s [ Inject.Reset ];
  step s
    ~events:
      [
        Bus (Rk86_stream.Commits.Reset { cycle = Clock.of_int s.now; epoch = 2 });
        Reset_release { cycle = Clock.of_int (s.now + 4) };
      ]
    [];
  (* the monitor has the keys: a repeat is not typed *)
  s.now <- 100_000;
  repeat ();
  Printf.printf "%d queued\n" (Inject.queued s.inj);
  held s;
  step s [ Inject.Policy Game ];
  repeat ();
  held s;
  step s (keyup s "KeyA");
  [%expect {|
      keys A
    0 queued
    down: none
      keys A
    down: A
    |}]

let%expect_test "repeats_in_the_monitor_type_once" =
  let s = start Monitor in
  for _ = 1 to 5 do
    step s (keydown s "KeyA" ~key:"a")
  done;
  Printf.printf "%d queued\n" (Inject.queued s.inj);
  [%expect {| 1 queued |}]

let%expect_test "no_repeat_after_an_up_or_a_blur" =
  let s = start Game in
  let down () = asked (keydown s "KeyA" ~key:"a") in
  down ();
  down ();
  asked (keyup s "KeyA");
  down ();
  down ();
  asked (blur s);
  (* the code is not held, so this is a new press *)
  down ();
  [%expect {|
    down A
    repeat A
    up A
    down A
    repeat A
    up A
    down A
    |}]

let%expect_test "two_codes_of_a_modifier" =
  List.iter
    (fun (left, right) ->
      let s = start Game in
      step s (keydown s left);
      step s (keydown s right);
      List.iter
        (fun (k, codes) ->
          Printf.printf "%s held by %s\n" (Inject.name k) (String.concat " " codes))
        (Web_keys.holders s.web);
      see s;
      step s (keyup s left);
      held s;
      step s (blur s);
      held s)
    [ ("ShiftLeft", "ShiftRight"); ("ControlLeft", "ControlRight") ];
  [%expect
    {|
      keys shift
    shift held by ShiftLeft ShiftRight
    down: shift
      keys none
    down: none
      keys ctrl
    ctrl held by ControlLeft ControlRight
    down: ctrl
      keys none
    down: none
    |}]

(* a machine whose guest does nothing *)
module Silent = struct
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

module Loop = Rk86_console_core.Loop.Make (Silent)

let codes =
  [ "KeyA"; "KeyB"; "Digit2"; "Enter"; "NumpadEnter"; "ShiftLeft"; "ShiftRight"; "ControlLeft" ]

let%expect_test "blur_leaves_no_key_down" =
  (* a down of a held code is a repeat; a policy change in between lets go of what is held *)
  let event =
    QCheck.Gen.(
      oneof_weighted
        [
          (8, map2 (fun down code -> `Key (down, code)) bool (oneof_list codes));
          (1, oneof_list [ `Policy Inject.Game; `Policy Monitor ]);
        ])
  in
  let gen = QCheck.make QCheck.Gen.(list_size (0 -- 30) event) in
  let run events =
    let config = { Inject.default with releases = true } in
    let loop = Loop.create ~config ~adaptive:false ~now_ms:(fun () -> 0.) () in
    let s = { web = Web_keys.empty; inj = Inject.create (); now = 0 } in
    let round requests =
      List.iter (Loop.request loop) requests;
      ignore (Loop.round loop)
    in
    round [ Inject.Policy Game ];
    List.iter
      (function
        | `Key (down, code) -> round (if down then keydown s code else keyup s code)
        | `Policy p -> round [ Inject.Policy p ])
      events;
    round [ Inject.Policy Game ];
    round (blur s);
    let none = Web_keys.holders s.web = [] in
    (* past the bound of a key that is never read *)
    for _ = 1 to 1 + (Inject.default.fallback / Loop.slice loop) do
      round []
    done;
    let sent = Inject.sent (Loop.inject loop) in
    Loop.close loop;
    none && sent = (0L, 0)
  in
  QCheck.Test.check_exn ~rand:(Random.State.make [| 86 |])
    (QCheck.Test.make ~name:"web keys" ~count:500 gen run)
