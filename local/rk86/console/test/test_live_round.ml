(* Loop.live_round against Loop.round: the same script at the same slices, the same state after every round. *)
module Clock = Rk86_clock
module Session = Rk86_engine.Session
module Stop = Rk86_engine.Stop
module Fixture = Rk86_engine_fixture.Fixture
open Rk86_console_lib
module L = Loop.Make (Rk86_engine.Cyclesim_engine)

let clock = Clock.of_int
let text s = List.map (fun k -> Inject.Tap k) (Rk86_console_machine.Harness.text s)

let create ?(tier = Rk86_observe.Samples.Console) ?(image = "") ~slice () =
  L.create ~tier ~image ~images:Fixture.images ~slice ~adaptive:false ()

type state = {
  cycle : Clock.t;
  clocks : int;
  hits : Stop.t;
  frames : int;
  frame_clock : Clock.t option;
  cells : Cells.t option;
  lines : Session.line list;
  notes : Inject.note list;
}

let state l ~clocks ~hits =
  {
    cycle = L.cycle l;
    clocks;
    hits;
    frames = L.frames l;
    frame_clock = L.frame_clock l;
    cells = L.cells l;
    lines = L.lines l;
    notes = L.notes l;
  }

(* every state of the script up to [until], which no round passes *)
let run ?image ~slice ~until script round =
  let l = create ?image ~slice () in
  List.iter
    (fun (at, requests) -> List.iter (fun r -> L.script l ~at:(clock at) (Loop.Request r)) requests)
    script;
  let states = ref [] in
  while Clock.O.(L.cycle l < clock until) do
    let clocks, hits = round l ~stop_at:(clock until) in
    states := state l ~clocks ~hits :: !states
  done;
  let session = Session.print (L.session l) in
  L.close l;
  (List.rev !states, session)

let general l ~stop_at =
  let b = L.round ~stop_at l in
  (b.L.clocks, b.hits)

let live l ~stop_at =
  let b = L.live_round ~stop_at l in
  (b.L.clocks, b.hits)

let compare name ?image ?(slice = 160_000) ~until script =
  let want, session = run ?image ~slice ~until script general in
  let got, session' = run ?image ~slice ~until script live in
  List.iteri
    (fun i (w, g) ->
      let same what ok =
        if not ok then
          failwith
            (Printf.sprintf "%s: other %s after round %d, at clock %s" name what i
               (Clock.to_string w.cycle))
      in
      same "clock" (Clock.equal w.cycle g.cycle);
      same "count of clocks" (w.clocks = g.clocks);
      same "hits" (w.hits = g.hits);
      same "count of frames" (w.frames = g.frames);
      same "clock of the frame" (w.frame_clock = g.frame_clock);
      same "cells" (w.cells = g.cells);
      same "log" (w.lines = g.lines);
      same "notes" (w.notes = g.notes))
    (List.combine want got);
  if session <> session' then failwith (name ^ ": another session");
  let last = List.nth want (List.length want - 1) in
  Printf.printf "%s: alike, %d frames, %d actions, notes:%s\n" name last.frames
    (List.length last.lines)
    (String.concat ""
       (List.map
          (fun (n : Inject.note) ->
            match n.what with Accepted _ -> " key" | _ -> " [" ^ Inject.note_to_string n ^ "]")
          last.notes))

let%expect_test "typing, and RESET inside a field" =
  compare "typing" ~until:4_500_000 [ (0, text "D0\n"); (3_654_321, [ Inject.Reset ]) ];
  [%expect
    {| typing: alike, 13 frames, 6 actions, notes: key key [@3654321 enter dropped: reset] |}]

let%expect_test "a load and its launch" =
  compare "load" ~slice:99_991 ~until:4_500_000
    [
      ( 300_000,
        [ Inject.Load { sha256 = Fixture.program_sha; entry = 0 }; Launch (Inject.launch_keys 0) ]
      );
    ];
  [%expect {| load: alike, 13 frames, 6 actions, notes: key key |}]

let%expect_test "a device that is not modelled" =
  (* mvi a,a4; sta 8003; lda a000; jmp 2 *)
  let image =
    Fixture.register
      (Rk86_console_machine.Scenarios.guest
         [ 0x3e; 0xa4; 0x32; 0x03; 0x80; 0x3a; 0x00; 0xa0; 0xc3; 0x02; 0x00 ])
  in
  compare "unmodelled" ~image ~until:4_000_000 [ (0, text "G\n") ];
  [%expect
    {| unmodelled: alike, 12 frames, 4 actions, notes: key key [@3568224 the program uses an 8255 feature that is not modelled] [@3568332 the program uses a ROM-disk feature that is not modelled] |}]

let%expect_test "the full tier is refused" =
  let l = create ~tier:Full ~slice:1_000 () in
  ignore (L.round l);
  let before = L.cycle l in
  (match L.live_round l with
  | _ -> print_endline "taken"
  | exception Invalid_argument m -> print_endline m);
  Printf.printf "moved: %b\n" (not (Clock.equal before (L.cycle l)));
  (match L.set_tier l Console with Ok () -> () | Error m -> failwith m);
  Printf.printf "in the console tier: %d clocks\n" (L.live_round l).clocks;
  L.close l;
  [%expect
    {|
    Loop.live_round: the full tier
    moved: false
    in the console tier: 1000 clocks
    |}]
