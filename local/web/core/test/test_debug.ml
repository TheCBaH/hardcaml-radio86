(* The debugger's controller over a scripted loop: it runs to the next stop of the kinds asked for, or
   to the end of the limit it is given. *)
module Stop = Rk86_session.Stop
module Debug = Rk86_web_core.Debug

type fake = {
  mutable clock : int;
  mutable script : (int * Stop.kind list) list;  (** the clocks that carry stops, in order *)
  mutable enabled : Stop.t;
  mutable breaks : int list;
  slice : int;
  mutable rounds : int;
}

module Fake = struct
  type t = fake
  type batch = { hits : Stop.t; clocks : int }

  let also t s = t.enabled <- s
  let set_breaks t l = t.breaks <- l

  (* up to the first clock of the slice or the limit that carries an enabled stop, which it includes *)
  let round ?limit t =
    t.rounds <- t.rounds + 1;
    let n = match limit with Some l -> min l t.slice | None -> t.slice in
    let last = t.clock + n - 1 in
    let fired (c, kinds) =
      if c > last then None
      else
        match List.filter (Stop.mem t.enabled) kinds with
        | [] -> None
        | ks -> Some (c, Stop.of_list ks)
    in
    let hit = List.find_map fired t.script in
    let stop_at, hits = match hit with Some (c, ks) -> (c, ks) | None -> (last, Stop.none) in
    let clocks = stop_at - t.clock + 1 in
    t.script <- List.filter (fun (c, _) -> c > stop_at) t.script;
    t.clock <- stop_at + 1;
    { hits; clocks }

  let hits (b : batch) = b.hits
  let clocks (b : batch) = b.clocks
end

module D = Debug.Make (Fake)

let fake ?(slice = 1_000) script =
  { clock = 0; script; enabled = Stop.none; breaks = []; slice; rounds = 0 }

let kinds s =
  String.concat "+"
    (List.filter_map
       (fun (k, n) -> if Stop.mem s k then Some n else None)
       [
         (Stop.Watched_fetch, "watched");
         (Stop.Ppi_read, "ppi");
         (Stop.Accepted_fetch, "fetch");
         (Stop.Break, "break");
         (Stop.Tick, "tick");
         (Stop.Frame, "frame");
       ])

let step_name = function Debug.Tstate -> "tstate" | Instr -> "instr" | Frame -> "frame"

let report = function
  | Debug.Target s -> "target " ^ kinds s
  | Interrupted { target; by } ->
      Printf.sprintf "interrupted %s by %s"
        (match target with Some k -> step_name k | None -> "run")
        (kinds by)
  | Exhausted { budget } -> Printf.sprintf "exhausted %d" budget
  | Paused -> "paused"

(* turns until the command is done *)
let finish d f =
  let rec go () =
    if f.rounds > 100_000 then failwith "no end";
    match D.turn d f with `More -> go () | `Stopped r -> r
  in
  go ()

let run d f command =
  Debug.start d command;
  let r = finish d f in
  Printf.printf "%s at %d after %d rounds\n" (report r) f.clock f.rounds

let%expect_test "each step kind stops on its own stop" =
  let d = Debug.create () in
  let f =
    fake
      [
        (8, [ Stop.Tick ]);
        (20, [ Stop.Tick; Stop.Accepted_fetch ]);
        (30, [ Stop.Frame ]);
        (50, [ Stop.Tick ]);
      ]
  in
  run d f (Debug.Step (Debug.Tstate, None));
  run d f (Debug.Step (Debug.Instr, None));
  run d f (Debug.Step (Debug.Frame, None));
  run d f (Debug.Step (Debug.Tstate, None));
  [%expect
    {|
    target tick at 9 after 1 rounds
    target fetch at 21 after 2 rounds
    target frame at 31 after 3 rounds
    target tick at 51 after 4 rounds
    |}]

let%expect_test "a breakpoint interrupts a frame step, and the next step reaches the frame" =
  let d = Debug.create () in
  Debug.set_break d 0x100 true;
  let f = fake [ (50, [ Stop.Accepted_fetch; Stop.Break ]); (100, [ Stop.Frame ]) ] in
  run d f (Debug.Step (Debug.Frame, None));
  Printf.printf "breaks given to the loop: %s\n"
    (String.concat " " (List.map (Printf.sprintf "%x") f.breaks));
  run d f (Debug.Step (Debug.Frame, None));
  [%expect
    {|
    interrupted frame by break at 51 after 1 rounds
    breaks given to the loop: 100
    target frame at 101 after 2 rounds
    |}]

let%expect_test "a run has no budget, a breakpoint ends it" =
  let d = Debug.create () in
  let f = fake ~slice:4_000_000 [ (40_000_000, [ Stop.Break ]) ] in
  Debug.set_break d 7 true;
  Debug.start d (Debug.Run None);
  for _ = 1 to 9 do
    assert (D.turn d f = `More)
  done;
  Printf.printf "%d clocks, still running: %b\n" f.clock (Debug.active d);
  run d f (Debug.Run None);
  Debug.set_break d 7 false;
  Printf.printf "breaks: %d\n" (List.length (Debug.breaks d));
  [%expect
    {|
    36000000 clocks, still running: true
    interrupted run by break at 40000001 after 11 rounds
    breaks: 0
    |}]

let%expect_test "a stop on the last clock of the budget is a hit, one clock later it is an expiry" =
  let d = Debug.create () in
  let f = fake [ (8, [ Stop.Tick ]); (26, [ Stop.Tick ]) ] in
  run d f (Debug.Step (Debug.Tstate, Some 9));
  run d f (Debug.Step (Debug.Tstate, Some 9));
  run d f (Debug.Step (Debug.Tstate, Some 9));
  [%expect
    {|
    target tick at 9 after 1 rounds
    exhausted 9 at 18 after 2 rounds
    target tick at 27 after 3 rounds
    |}]

let%expect_test "a budget shorter than the slice ends exactly there, and a step has a default" =
  let d = Debug.create () in
  let f = fake ~slice:1_000 [] in
  run d f (Debug.Step (Debug.Frame, Some 100));
  run d f (Debug.Run (Some 2_500));
  run d f (Debug.Step (Debug.Tstate, None));
  Printf.printf "default budget %d\n" Debug.step_budget;
  [%expect
    {|
    exhausted 100 at 100 after 1 rounds
    exhausted 2500 at 2600 after 4 rounds
    exhausted 16000000 at 16002600 after 16004 rounds
    default budget 16000000
    |}]

let%expect_test "a pause ends the command, and the controller is then idle" =
  let d = Debug.create () in
  let f = fake ~slice:100 [] in
  Debug.start d (Debug.Run None);
  assert (D.turn d f = `More);
  Debug.start d Debug.Pause;
  Printf.printf "%s\n" (report (finish d f));
  Printf.printf "active: %b\n" (Debug.active d);
  (match D.turn d f with
  | _ -> print_endline "turned"
  | exception Invalid_argument _ -> print_endline "no command");
  [%expect {|
    paused
    active: false
    no command
    |}]

let%expect_test "a breakpoint and a target on one clock: the target, with both" =
  let d = Debug.create () in
  let f = fake [ (30, [ Stop.Accepted_fetch; Stop.Break ]) ] in
  Debug.set_break d 0x30 true;
  run d f (Debug.Step (Debug.Instr, None));
  [%expect {| target fetch+break at 31 after 1 rounds |}]

let%expect_test "the break set reaches the loop at the next turn" =
  let d = Debug.create () in
  let f = fake [] in
  Debug.set_break d 0x20 true;
  Debug.set_break d 0x10 true;
  Debug.set_break d 0x10 true;
  Debug.start d (Debug.Run (Some 1));
  ignore (finish d f);
  Printf.printf "%s\n" (String.concat " " (List.map (Printf.sprintf "%x") f.breaks));
  (match Debug.set_break d 0x10000 true with
  | () -> print_endline "accepted"
  | exception Invalid_argument _ -> print_endline "refused");
  (match Debug.start d (Debug.Run (Some 0)) with
  | () -> print_endline "accepted"
  | exception Invalid_argument _ -> print_endline "refused");
  [%expect {|
    10 20
    refused
    refused
    |}]
