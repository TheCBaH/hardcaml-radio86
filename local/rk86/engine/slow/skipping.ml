(* The batched engine passing over the quiet clocks against one running every clock, on the two games
   played through keys, with runs that end at each kind of stop, a breakpoint, a RESET and a load:
   every run returns the same bytes, clock and hits. *)
module Clock = Rk86_clock
module Fixture = Rk86_engine_fixture.Fixture
module Session = Rk86_engine.Session
module Stop = Rk86_engine.Stop

module Skip = Rk86_engine_batched.Make (struct
  let options = { Rk86_engine_batched.default with skip = true }
end)

let ms = 16_000
let slice = 700_001

(* G 0 Enter as rk86-js types them, then a key that starts the game and moves *)
let keys game =
  let moves =
    match game with
    | "tetris1" -> ([ "1" ], [ "7"; "9"; "8"; "space" ])
    | _ -> ([ "space" ], [ "right"; "down"; "left"; "up" ])
  in
  let start, moves = moves in
  List.mapi (fun i k -> (1000 + (100 * i), k)) [ "G"; "0"; "enter" ]
  @ List.map (fun k -> (2100, k)) start
  @ List.init 30 (fun i -> (3000 + (300 * i), List.nth moves (i mod List.length moves)))

let actions game =
  let press (at, name) =
    let keys = Fixture.key name in
    [
      (at * ms, Session.Keys { keys; modifiers = 0 });
      (* an odd clock, to end runs and apply keys between enables *)
      (((at + 50) * ms) + 5, Session.Keys { keys = 0L; modifiers = 0 });
    ]
  in
  List.concat_map press (keys game)
  @ [
      (12_500 * ms, Session.Reset);
      (13_000 * ms, Session.Load { sha256 = Fixture.program_sha; entry = 0 });
    ]

let stops =
  [|
    Stop.none;
    Stop.of_list [ Ppi_read ];
    Stop.of_list [ Accepted_fetch ];
    Stop.of_list [ Frame ];
    Stop.of_list [ Tick ];
    Stop.of_list [ Watched_fetch ];
    Stop.of_list [ Break ];
  |]

let play (game : Oracle.game) =
  let image, _, _ = Oracle.tape game in
  let create_full () = Rk86_engine_batched.create ~tier:Console ~images:Fixture.images ~image () in
  let a = create_full () and b = Skip.create ~tier:Console ~images:Fixture.images ~image () in
  (* the monitor's wait for a key *)
  Rk86_engine_batched.set_break a 0xfe63 true;
  Skip.set_break b 0xfe63 true;
  let total = 14_000 * ms in
  let rec go n actions =
    let now = Clock.to_int (Rk86_engine_batched.cycle a) in
    match actions with
    | (at, action) :: rest when at <= now ->
        Rk86_engine_batched.apply a action;
        Skip.apply b action;
        go n rest
    | _ when now >= total -> n
    | _ ->
        let next = match actions with (at, _) :: _ -> at | [] -> total in
        (* a stop of a level fires again and again: each is followed by a run without one *)
        let stop = if n mod 2 = 0 then stops.(n / 2 mod Array.length stops) else Stop.none in
        let clocks = max 1 (min slice (next - now)) in
        let x = Rk86_engine_batched.run a ~clocks ~stop () and y = Skip.run b ~clocks ~stop () in
        if
          x <> y
          || Rk86_engine_batched.cycle a <> Skip.cycle b
          || Rk86_engine_batched.hits a <> Skip.hits b
        then failwith (Printf.sprintf "skipping %s: they differ at clock %d" game.name now);
        go (n + 1) actions
  in
  let runs = go 0 (actions game.name) in
  let ram e = Option.get e in
  let a_ram = ram (Rk86_engine_batched.ram a) and b_ram = ram (Skip.ram b) in
  for address = 0 to Rk86.Ram.words - 1 do
    if a_ram address <> b_ram address then
      failwith (Printf.sprintf "skipping %s: the RAM differs at %04x" game.name address)
  done;
  Rk86_engine_batched.close a;
  Skip.close b;
  Printf.printf "skipping %s: %d runs, identical\n%!" game.name runs

let run () = List.iter play Oracle.games
