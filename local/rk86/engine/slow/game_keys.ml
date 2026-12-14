(* The game policy on the real tapes (design 7.3): a game is launched through the console's loop, which ends in
   the game policy by itself; the key its case plays then changes the response range of its RAM, and
   changes nothing when no key is pressed. Gameplay keys then change the screen the same way. The tapes are read
   at run time and only digests of their RAM are shown. *)
module Events = Rk86_observe.Events
module Fixture = Rk86_engine_fixture.Fixture
module L = Rk86_console_lib.Loop.Make (Rk86_engine_batched)
open Rk86_console_lib

let ms = Inject.ms
let getc = match Rk86_observe.Observe.Watch.monitor with a :: _ -> a | [] -> assert false
let fail fmt = Printf.ksprintf failwith fmt

(* the keys of the game: its case's, then those that play it, as rk86-js and the screens show *)
type spec = { game : Oracle.game; play : string; range : int * int; moves : string list }

let specs =
  let moves = function
    | "tetris1" -> [ "left"; "right"; "f1"; "f2"; "home" ]
    | _ -> [ "right"; "down" ]
  in
  List.map
    (fun (game : Oracle.game) ->
      match Rk86.Case.parse (Oracle.file game.case) with
      | Error e -> fail "%s: %s" game.case e
      | Ok { play = Some { play_key = Some play; _ }; response = Some { range; _ }; _ } ->
          { game; play; range; moves = moves game.name }
      | Ok _ -> fail "%s: no key played" game.case)
    Oracle.games

type input = Press_release | Tap

type run = {
  l : L.t;
  checkpoint : int;  (** the clock of the program's first wait for a key after its launch *)
}

let advance l c =
  let stop_at = Rk86_clock.of_int c in
  while Rk86_clock.O.(L.cycle l < stop_at) do
    ignore (L.round ~stop_at l)
  done

let digest l (lo, hi) =
  let ram = Option.get (L.ram l) in
  I8080_trace.Sha256.hex (String.init (hi - lo + 1) (fun i -> Char.chr (ram (lo + i))))

let screen = (0x76d0, 0x7ff3)

(* the machine from RESET, its launch typed, until the program first waits for a key *)
let launched ~game ~config =
  let image, entry, _ = Oracle.tape game in
  let l = L.create ~config ~image ~images:Fixture.images ~slice:160_000 ~adaptive:false () in
  L.request l (Start (Inject.launch_keys entry));
  let limit = ms 6000 in
  let seen = ref None in
  while !seen = None do
    if Rk86_clock.to_int (L.cycle l) >= limit then
      fail "%s: no wait for a key after the launch by %d ms (%s; %s)" game.name
        (Rk86_clock.to_int (L.cycle l) / 16_000)
        (Inject.phase (L.inject l))
        (String.concat "; " (List.map Inject.note_to_string (L.notes l)));
    let b = L.round l in
    let started = config.Inject.game_on_launch = false || Inject.policy (L.inject l) = Game in
    if started then
      List.iter
        (function
          | Events.Fetch { cycle; addr } when addr = getc && !seen = None ->
              seen := Some (Rk86_clock.to_int cycle)
          | _ -> ())
        b.events
  done;
  { l; checkpoint = Option.get !seen }

let send l ~input ~at ~hold name =
  let k = Inject.key name in
  let script at r = L.script l ~at:(Rk86_clock.of_int at) (Request r) in
  match input with
  | Press_release ->
      script at (Press k);
      script (at + hold) (Release k)
  | Tap -> script at (Tap k)

let key_ms = 70
let config = Inject.default

(* the response range before the class key (or none) and a second after it *)
let response spec ~input ~pressed =
  let r = launched ~game:spec.game ~config in
  let before = digest r.l spec.range in
  let at = r.checkpoint + ms 300 in
  if pressed then send r.l ~input ~at ~hold:(ms key_ms) spec.play;
  advance r.l (at + ms 600);
  let after = digest r.l spec.range in
  (r, before, after, Inject.policy (L.inject r.l))

(* the screen a time after the class key and a move, or without the move *)
let moved spec ~input ~config ~move =
  let r = launched ~game:spec.game ~config in
  let at = r.checkpoint + ms 300 in
  send r.l ~input ~at ~hold:(ms key_ms) spec.play;
  let at = at + ms 800 in
  Option.iter (fun m -> send r.l ~input ~at ~hold:(ms key_ms) m) move;
  advance r.l (at + ms 300);
  (digest r.l screen, Inject.policy (L.inject r.l), L.notes r.l)

let short d = String.sub d 0 12

let check spec =
  let name = spec.game.name in
  let ok what c = if not c then fail "%s: %s" name what in
  List.iter
    (fun (label, input) ->
      let r, a0, a1, policy = response spec ~input ~pressed:false in
      ok "the launch ends in the game policy" (policy = Game);
      ok "no key, no response" (a0 = a1);
      ignore r;
      let _, b0, b1, _ = response spec ~input ~pressed:true in
      ok "the key before it changes nothing" (b0 = a0);
      ok (Printf.sprintf "the %s of %S changes the response range" label spec.play) (b1 <> b0);
      Printf.printf "%s %s: response range %s, %s with %S\n%!" name label (short a1) (short b1)
        spec.play)
    [ ("press and release", Press_release); ("tap", Tap) ];
  let base, _, _ = moved spec ~input:Press_release ~config ~move:None in
  let again, _, _ = moved spec ~input:Press_release ~config ~move:None in
  ok "a run with no move is the same twice" (base = again);
  let move label input m =
    let d, policy, notes = moved spec ~input ~config ~move:(Some m) in
    ok "the game policy to the end" (policy = Game);
    ok "no key timed out"
      (not
         (List.exists
            (fun (n : Inject.note) -> match n.what with Timeout _ -> true | _ -> false)
            notes));
    ok (Printf.sprintf "the %s of %S changes the screen" label m) (d <> base);
    Printf.printf "%s %s %S: screen %s, not %s\n%!" name label m (short d) (short base)
  in
  List.iter (move "press and release" Press_release) spec.moves;
  move "tap" Tap (List.hd spec.moves);
  (* what the monitor policy did with the same key: nothing, which is why a launch selects the game's *)
  let monitor = { config with game_on_launch = false } in
  let m = List.hd spec.moves in
  let base, _, _ = moved spec ~input:Press_release ~config:monitor ~move:None in
  let d, _, _ = moved spec ~input:Press_release ~config:monitor ~move:(Some m) in
  Printf.printf "%s monitor policy %S: %s\n%!" name m (if d = base then "nothing" else "a change")

let run () =
  List.iter
    (fun spec ->
      let t0 = Unix.gettimeofday () in
      check spec;
      Printf.printf "game keys %s (%.1f s)\n%!" spec.game.name (Unix.gettimeofday () -. t0))
    specs
