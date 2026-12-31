(* [Loop.set_tier] against loops that had the new tier from boot, on the builds that cannot link
   Retier_scenarios, and what a switch costs after minutes of machine time. *)
module Clock = Rk86_clock
module Events = Rk86_stream.Events
module Samples = Rk86_stream.Samples
module Session = Rk86_session.Session
module Decode = Rk86_session.Decode
module Inject = Rk86_console_core.Inject

(* hlt *)
let program = "\x76"
let sha256 = Session.digest program
let key = Inject.key
let c = Clock.of_int
let other : Samples.tier -> Samples.tier = function Full -> Console | Console -> Full
let name : Samples.tier -> string = function Full -> "full" | Console -> "console"

module Make
    (E : Rk86_session.Engine.S)
    (Env : sig
      val now_ms : unit -> float
    end) =
struct
  module Loop = Rk86_console_core.Loop.Make (E)

  type run = { loop : Loop.t; mutable events : Events.t list  (** newest first *) }

  let create tier =
    let images ~sha256:s = if s = sha256 then program else failwith ("no image " ^ s) in
    let loop = Loop.create ~tier ~images ~adaptive:false ~now_ms:Env.now_ms () in
    { loop; events = [] }

  let script r at item = Loop.script r.loop ~at:(c at) item
  let now r = Clock.to_int (Loop.cycle r.loop)

  let round r limit =
    let b = Loop.round ~limit r.loop in
    r.events <- List.rev_append b.events r.events

  let drive r until =
    while now r < until do
      round r (until - now r)
    done

  (* only the events from the switch on are compared, and all of a run's would not fit node's heap *)
  let mark r = r.events <- []

  let set_tier r tier =
    (match Loop.set_tier r.loop tier with Ok () -> () | Error m -> failwith m);
    if Loop.tier r.loop <> tier then failwith "not the tier asked for"

  let log r =
    String.concat "\n"
      (Session.print (Loop.session r.loop) :: List.map Inject.note_to_string (Loop.notes r.loop))

  (* [live] was last switched at clock [at], and each run holds its events from there *)
  let compare what ~at ~to_ live reference =
    let at = c at in
    let ea, eb =
      Rk86_retier_compare.events ~c:at ~to_ ~live:(List.rev live.events)
        ~reference:(List.rev reference.events)
    in
    let snapshot r = Decode.snapshot (Loop.decoder r.loop) in
    let bad =
      List.filter_map
        (fun (ok, part) -> if ok then None else Some part)
        [
          (log live = log reference, "log");
          (List.equal String.equal ea eb, "events");
          (Loop.cells live.loop = Loop.cells reference.loop, "screen");
          (snapshot live = Rk86_retier_compare.snapshot ~c:at (snapshot reference), "registers");
        ]
    in
    Printf.printf "%s, to %s at %d: %s, %d events\n" what (name to_) (Clock.to_int at)
      (if bad = [] then "as from boot" else "DIFFERS in " ^ String.concat ", " bad)
      (List.length eb)

  (* switched once at [at], with [during] asked for then *)
  let once what ?(during = []) ~setup ~at ~until tier =
    let to_ = other tier in
    let live = create tier and reference = create to_ in
    setup live;
    drive live at;
    mark live;
    List.iter (Loop.request live.loop) during;
    set_tier live to_;
    if during <> [] then Loop.boundary live.loop;
    drive live until;
    setup reference;
    List.iter (fun q -> script reference at (Request q)) during;
    drive reference at;
    mark reference;
    drive reference until;
    compare what ~at ~to_ live reference

  (* switched at each of [points], the clocks of the run's own rounds when empty, ending in [tier] *)
  let repeatedly what ~setup ~points ~until tier =
    let live = create tier and reference = create tier in
    setup live;
    let at = ref 0 and switched = ref 0 in
    let flip () =
      at := now live;
      mark live;
      set_tier live (other (Loop.tier live.loop));
      incr switched
    in
    (match points with
    | [] ->
        while now live < until - 1_000_000 do
          round live (until - 1_000_000 - now live);
          flip ()
        done
    | _ ->
        List.iter
          (fun p ->
            drive live p;
            flip ())
          points);
    if Loop.tier live.loop <> tier then flip ();
    drive live until;
    setup reference;
    drive reference !at;
    mark reference;
    drive reference until;
    if !switched < 20 then failwith "too few switches";
    compare what ~at:!at ~to_:tier live reference

  let main () =
    let press r =
      script r 1_000 (Request (Policy Game));
      script r 100_000 (Request (Press (key "A")))
    in
    let load r = script r 100_000 (Request (Load { sha256; entry = 0 })) in
    let typing r =
      List.iter (fun k -> script r 0 (Request (Tap (key k)))) [ "D"; "0"; ","; "1"; "enter" ]
    in
    List.iter
      (fun tier ->
        once "a press" ~during:[ Release (key "A") ] ~setup:press ~at:120_000 ~until:320_000 tier;
        once "a load" ~during:[ Tap (key "A") ] ~setup:load ~at:110_000 ~until:300_000 tier;
        once "typing" ~setup:typing ~at:3_000_000 ~until:5_000_000 tier;
        repeatedly "20 switches" ~setup:typing
          ~points:(List.init 20 (fun i -> 3_000_000 + (i * 77_777)))
          ~until:5_000_000 tier;
        repeatedly "every round" ~setup:typing ~points:[] ~until:5_000_000 tier)
      [ Samples.Console; Full ]

  (* the console's loop to [minutes] of machine time, then ten switches each way: the switch, and the
     rounds to the first whole instruction after it *)
  let time minutes =
    let r = create Console in
    let spread what l =
      let a = Array.of_list (List.sort Float.compare l) in
      Printf.sprintf "%s %.2f ms (%.2f to %.2f)" what
        a.(Array.length a / 2)
        a.(0)
        a.(Array.length a - 1)
    in
    let timed f =
      let t = Env.now_ms () in
      f ();
      Env.now_ms () -. t
    in
    let instruction () =
      let seen = ref false in
      while not !seen do
        let b = Loop.round r.loop in
        seen :=
          List.exists
            (function Events.Cpu { ev = Instr (Instruction _); _ } -> true | _ -> false)
            b.events
      done
    in
    List.iter
      (fun m ->
        let until = Clock.of_int64 (Int64.mul (Int64.of_int m) 960_000_000L) in
        Loop.set_slice r.loop 1_000_000;
        let start = Env.now_ms () in
        while Clock.O.(Loop.cycle r.loop < until) do
          ignore (Loop.round r.loop ~stop_at:until)
        done;
        let ran = (Env.now_ms () -. start) /. 1000. in
        Loop.set_slice r.loop 160_000;
        let full = ref [] and first = ref [] and console = ref [] in
        for _ = 1 to 10 do
          full := timed (fun () -> set_tier r Full) :: !full;
          first := timed instruction :: !first;
          console := timed (fun () -> set_tier r Console) :: !console;
          ignore (Loop.round r.loop)
        done;
        Printf.printf "after %d min (ran %.0f s): %s; %s; %s\n%!" m ran (spread "to full" !full)
          (spread "first instruction" !first)
          (spread "to console" !console))
      minutes
end
