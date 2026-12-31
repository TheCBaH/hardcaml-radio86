(* Random event streams against the injector: the claims of the policy that hold whatever the guest
   does. The guest is open-loop but for RESET, whose assertion and release follow the actions. *)
open Unit
module Clock = Rk86_clock
module Gen = QCheck.Gen
module Events = Rk86_observe.Events
module Inject = Rk86_console_lib.Inject

type ev = Fetch_ of int * int | Scan_ of int | Read_ of int * int * int
type req = Tap_ of string | Press_ of string | Release_ of string | Reset_ | Load_
type spec = { gap : int; evs : ev list; reqs : req list; final : bool }

let keys = [ "A"; "B"; "G"; "f4"; "ruslat"; "enter" ]
let addresses = [ getc; getc; taken; taken; f4_at; ruslat_at; putc; 0x1234 ]

let gen_ev =
  let open Gen in
  oneof
    [
      map2 (fun o a -> Fetch_ (o, a)) (int_bound 200) (oneof_list addresses);
      map (fun o -> Scan_ o) (int_bound 200);
      map3
        (fun o pa data -> Read_ (o, pa, data))
        (int_bound 200)
        (oneof_list [ 0; 0xff; 0xfd ])
        (oneof_list [ 0; 0xff; 0xfe ]);
    ]

let gen_req =
  let open Gen in
  oneof_weighted
    [
      (8, map (fun k -> Tap_ k) (oneof_list keys));
      (2, map (fun k -> Press_ k) (oneof_list keys));
      (2, map (fun k -> Release_ k) (oneof_list keys));
      (1, return Reset_);
      (1, return Load_);
    ]

let gen_spec =
  let open Gen in
  let* gap =
    oneof_weighted
      [ (6, int_range 1 40); (3, int_range 100 6_000); (1, int_range 3_000_000 90_000_000) ]
  in
  let* evs = list_size (int_bound 8) gen_ev in
  let* reqs = oneof_weighted [ (3, return []); (1, list_size (int_range 1 2) gen_req) ] in
  let* final = oneof_weighted [ (30, return false); (1, return true) ] in
  return { gap; evs; reqs; final }

let print_spec s =
  Printf.sprintf "gap %d, %d events, %d requests%s" s.gap (List.length s.evs) (List.length s.reqs)
    (if s.final then ", final" else "")

let sha = Session.digest "x"

let request = function
  | Tap_ k -> Inject.Tap (key k)
  | Press_ k -> Press (key k)
  | Release_ k -> Release (key k)
  | Reset_ -> Reset
  | Load_ -> Load { sha256 = sha; entry = 0 }

let popcount x =
  let rec go n x = if x = 0L then n else go (n + 1) (Int64.logand x (Int64.sub x 1L)) in
  go 0 x

let counts = Hashtbl.create 8
let count k = Hashtbl.replace counts k (1 + Option.value (Hashtbl.find_opt counts k) ~default:0)
let fail fmt = Printf.ksprintf failwith fmt
let cycle e = Clock.to_int (Events.cycle e)
let by_cycle a b = compare (cycle a) (cycle b)

(* the row of the key of the keyboard word [kb] reads high in a read of port B, or the key has none *)
let row_high kb d =
  kb = 0L
  || List.exists
       (fun n -> Int64.logand kb (Int64.shift_left 1L n) <> 0L && d land (1 lsl (n mod 8)) <> 0)
       (List.init 64 Fun.id)

type run = {
  mutable inj : Inject.t;
  mutable sched : Session.Schedule.t;
  mutable now : int;
  mutable future : Events.t list;  (** RESET's assertions and releases still to come *)
  mutable window : int * int;
  mutable polled : bool;  (** a wait for a key since the last release of RESET *)
  mutable released : (int * int64) option;  (** the last release: its clock and key *)
  mutable clear : int;  (** scans since it that show the key up *)
  mutable up_timeout : bool;
  mutable pressed_at : int option;
}

let step r sp =
  let before = r.now in
  let target = before + sp.gap in
  let target =
    match next_deadline r.inj with Some d when d > before && d < target -> d | _ -> target
  in
  let span = target - before in
  let ws, we = r.window in
  let fresh =
    List.filter_map
      (fun e ->
        let at k = before + (k mod span) in
        let e =
          match e with
          | Fetch_ (k, a) -> fetch (at k) a
          | Scan_ k -> scan (at k)
          | Read_ (k, pa, data) -> read (at k) ~pa ~data
        in
        let c = cycle e in
        if c >= ws && c < we then None else Some e)
      sp.evs
  in
  let delivered, later = List.partition (fun e -> cycle e < target) r.future in
  r.future <- later;
  let events = List.stable_sort by_cycle (delivered @ fresh) in
  let prev_keys = fst (Inject.sent r.inj) in
  let t, out =
    Inject.step ~final:sp.final r.inj ~now:(Clock.of_int target) ~events
      ~requests:(List.map request sp.reqs)
  in
  r.inj <- t;
  r.now <- target;
  List.iter
    (function
      | Events.Reset_release _ -> r.polled <- false
      | Fetch { addr; _ } when addr = getc -> r.polled <- true
      | Ppi { write = false; port = Some 1; pa = Some pa; data = Some d; cycle; _ } -> (
          match r.released with
          | Some (a, kb) when Clock.to_int cycle >= a && pa land 0xff = 0 && row_high kb d ->
              r.clear <- r.clear + 1
          | _ -> ())
      | _ -> ())
    events;
  List.iter
    (fun (n : Inject.note) ->
      count
        (match n.what with
        | Accepted _ -> "accepted"
        | Late _ -> "late"
        | Timeout { wait = Down; _ } -> "timeout down"
        | Timeout { wait = Up; _ } -> "timeout up"
        | Dropped _ -> "dropped"
        | Boot_failed _ -> "boot failed"
        | Stalled _ -> "stalled"
        | Refused _ -> "refused"
        | Game_keys -> "game keys"
        | Unmodelled _ -> "unmodelled"))
    out.notes;
  List.iter
    (function
      | Session.Keys { keys = 0L; modifiers = 0 } -> count "release"
      | Keys _ -> count "press"
      | Reset -> count "reset"
      | Load _ -> count "load"
      | _ -> ())
    out.actions;
  List.iter
    (fun (n : Inject.note) ->
      match n.what with
      | Timeout { wait = Up; _ } -> r.up_timeout <- true
      | Accepted { by; _ } ->
          let p = Option.value r.pressed_at ~default:max_int in
          if
            not
              (List.exists
                 (function
                   | Events.Fetch { addr; cycle } -> addr = by && Clock.to_int cycle >= p
                   | _ -> false)
                 events)
          then fail "accepted at %d with no completion after the press at %d" target p
      | _ -> ())
    out.notes;
  if sp.final then begin
    if out.actions <> [] then fail "an action at the final clock %d" target;
    match Session.Schedule.admit r.sched ~at:(Clock.of_int target) Stop with
    | Ok _ -> ()
    | Error m -> fail "a stop refused at the final clock: %s" m
  end;
  List.iter
    (fun a ->
      (match Session.Schedule.admit r.sched ~at:(Clock.of_int target) a with
      | Ok s -> r.sched <- s
      | Error m -> fail "the schedule refuses %s at %d: %s" (show_action a) target m);
      match a with
      | Session.Reset | Load _ ->
          let rel =
            Clock.to_int (Option.get (Session.Schedule.release a ~at:(Clock.of_int target)))
          in
          r.window <- (target, rel);
          r.future <- List.stable_sort by_cycle (r.future @ [ reset target; release rel ]);
          r.released <- None;
          r.pressed_at <- None
      | Keys { keys = k; modifiers = m } when k <> 0L || m <> 0 ->
          if not r.polled then fail "a press at %d before the first wait for a key" target;
          (match r.released with
          | Some _ when r.clear < Inject.default.scans && not r.up_timeout ->
              fail "a press at %d after %d scans that show the last key up" target r.clear
          | _ -> ());
          r.pressed_at <- Some target;
          r.released <- None
      | Keys _ ->
          r.released <- Some (target, prev_keys);
          r.clear <- 0;
          r.up_timeout <- false
      | Stop | Checkpoint _ -> ())
    out.actions;
  let k, m = Inject.sent r.inj in
  if popcount k > 1 then fail "two keys down at %d" target;
  let phase = Inject.phase r.inj in
  if (k <> 0L || m <> 0) && phase <> "pressed" then fail "keys down in %s at %d" phase target;
  (match next_deadline r.inj with
  | Some d when d <= target && not sp.final -> fail "a deadline %d is left at %d" d target
  | _ -> ());
  if
    List.mem phase [ "pressed"; "releasing"; "draining" ]
    && not (Rk86_engine.Stop.mem (Inject.stop r.inj) Watched_fetch)
  then fail "no stop at fetches in %s" phase

let run specs =
  let r =
    {
      inj = Inject.create ();
      sched = Session.Schedule.initial;
      now = 0;
      future = [ reset 0; release Session.reset_clocks ];
      window = (0, Session.reset_clocks);
      polled = false;
      released = None;
      clear = 0;
      up_timeout = false;
      pressed_at = None;
    }
  in
  List.iter (step r) specs;
  true

let%expect_test "invariants" =
  let test =
    QCheck.Test.make ~name:"injector" ~count:2000
      (QCheck.make ~print:(QCheck.Print.list print_spec)
         (Gen.list_size (Gen.int_range 1 60) gen_spec))
      run
  in
  (match QCheck.Test.check_exn ~rand:(Random.State.make [| 86 |]) test with
  | () ->
      List.iter
        (fun (k, n) -> Printf.printf "%s: %d\n" k n)
        (List.sort compare (List.of_seq (Hashtbl.to_seq counts)))
  | exception e -> print_endline (Printexc.to_string e));
  [%expect
    {|
    accepted: 3493
    boot failed: 1367
    dropped: 7297
    late: 520
    load: 1276
    press: 5518
    refused: 564
    release: 4325
    reset: 1265
    stalled: 46
    timeout down: 1031
    timeout up: 244
    |}]

(* the matrix word and modifier bits of a key of [keys] *)
let word (k : Inject.key) =
  match k.key with
  | Rk86.Keyboard.Matrix n -> (Int64.shift_left 1L n, 0)
  | Modifier m -> (0L, 1 lsl m)

(* the game policy: whatever the guest reads, every key is let go once the console has released its
   own and the bounds have passed, and every action is one the schedule admits *)
let run_game ~releases specs =
  let config = { Inject.default with releases } in
  let host = ref [] in
  let holds =
    List.iter (function
      | Press_ k -> host := k :: List.filter (( <> ) k) !host
      | Release_ k -> host := List.filter (( <> ) k) !host
      | Tap_ _ | Reset_ | Load_ -> ())
  in
  let inj = ref (Inject.create ~config ())
  and sched = ref Session.Schedule.initial
  and now = ref 20 in
  let apply (t, (out : Inject.out)) =
    inj := t;
    List.iter
      (fun a ->
        match Session.Schedule.admit !sched ~at:(Clock.of_int !now) a with
        | Ok s -> sched := s
        | Error m -> fail "the schedule refuses %s at %d: %s" (show_action a) !now m)
      out.actions;
    match next_deadline !inj with
    | Some d when d <= !now -> fail "a deadline %d is left at %d" d !now
    | _ -> ()
  in
  apply
    (Inject.step !inj ~now:(Clock.of_int !now)
       ~events:[ reset 0; release 4 ]
       ~requests:[ Inject.Policy Game ]);
  List.iter
    (fun sp ->
      let before = !now in
      let target = before + sp.gap in
      let span = target - before in
      let events =
        List.sort_uniq compare
          (List.filter_map
             (function
               | Fetch_ _ -> None
               | Scan_ k -> Some (before + (k mod span), scan (before + (k mod span)))
               | Read_ (k, pa, data) ->
                   Some (before + (k mod span), read (before + (k mod span)) ~pa ~data))
             sp.evs)
      in
      now := target;
      apply
        (Inject.step !inj ~now:(Clock.of_int target) ~events:(List.map snd events)
           ~requests:
             (List.filter_map (function Reset_ | Load_ -> None | r -> Some (request r)) sp.reqs));
      holds sp.reqs;
      let down = fst (Inject.sent !inj) and mods = snd (Inject.sent !inj) in
      if releases then
        List.iter
          (fun k ->
            let kb, m = word (key k) in
            if Int64.logand down kb <> kb || mods land m <> m then
              fail "%s let go at %d while held" k target)
          !host)
    specs;
  (* the console lets go of its keys, and the bounds run out *)
  now := !now + 1;
  apply
    (Inject.step !inj ~now:(Clock.of_int !now) ~events:[]
       ~requests:(List.map (fun k -> Inject.Release (key k)) keys));
  let rec drain n =
    match next_deadline !inj with
    | Some d when n > 0 ->
        now := max (d + 1) (!now + 1);
        apply (Inject.advance !inj ~now:(Clock.of_int !now));
        drain (n - 1)
    | _ -> ()
  in
  drain 200;
  if Inject.sent !inj <> (0L, 0) then fail "keys down after the end";
  true

let%expect_test "game_invariants" =
  List.iter
    (fun releases ->
      let test =
        QCheck.Test.make ~name:"game" ~count:1000
          (QCheck.make ~print:(QCheck.Print.list print_spec)
             (Gen.list_size (Gen.int_range 1 60) gen_spec))
          (run_game ~releases)
      in
      match QCheck.Test.check_exn ~rand:(Random.State.make [| 86 |]) test with
      | () -> print_endline "ok"
      | exception e -> print_endline (Printexc.to_string e))
    [ false; true ];
  [%expect {|
    ok
    ok
    |}]
