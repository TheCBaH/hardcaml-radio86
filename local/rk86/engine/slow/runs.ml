(* The engines under test, as the same thing to drive and decode. *)
module Samples = Rk86_observe.Samples
module Observe = Rk86_observe.Observe
module Events = Rk86_observe.Events
module Stop = Rk86_engine.Stop

type t = {
  name : string;
  run : clocks:int -> ?stop:Stop.t -> unit -> string;
  cycle : unit -> int;
  ram : unit -> (int -> int) option;
  keys : int64 -> unit;
  apply : Rk86_engine.Session.action -> unit;
  decoder : Observe.decoder;
}

let make ?(image = "") name (module E : Rk86_engine.Engine.S) ~tier =
  let e = E.create ~tier ~images:Rk86_engine_fixture.Fixture.images ~image () in
  {
    name;
    run = (fun ~clocks ?stop () -> E.run e ~clocks ?stop ());
    cycle = (fun () -> Rk86_clock.to_int (E.cycle e));
    ram = (fun () -> E.ram e);
    keys = (fun keys -> E.apply e (Keys { keys; modifiers = 0 }));
    apply = E.apply e;
    decoder = Observe.of_samples Rk86_observe.Bindings.top (E.header e);
  }

let cyclesim = ("cyclesim", (module Rk86_engine.Cyclesim_engine : Rk86_engine.Engine.S))
let c = ("c", (module Rk86_engine_c : Rk86_engine.Engine.S))
let verilator = ("verilator", (module Rk86_engine_verilator : Rk86_engine.Engine.S))
let batched = ("batched", (module Rk86_engine_batched : Rk86_engine.Engine.S))
let all = [ cyclesim; c; verilator; batched ]
let create ?image ~tier (name, m) = make ?image name m ~tier

(* the events of a batch *)
let decode t batch =
  match Observe.decode t.decoder batch with
  | Ok (l, _) -> l
  | Error e -> failwith (t.name ^ ": decode: " ^ e)

let step t ~clocks = decode t (t.run ~clocks ())
let finish t = Observe.close t.decoder

let show e =
  match Events.to_text e with
  | Some text -> text
  | None -> Printf.sprintf "@%s (no text)" (Rk86_clock.to_string (Events.cycle e))

(* [None] when equal, else where they differ *)
let difference a b =
  let rec go k = function
    | x :: xs, y :: ys -> if x = y then go (k + 1) (xs, ys) else Some (k, show x, show y)
    | [], [] -> None
    | x :: _, [] -> Some (k, show x, "(end)")
    | [], y :: _ -> Some (k, "(end)", show y)
  in
  go 0 (a, b)

let same ~what ~reference ~other a b =
  match difference a b with
  | None -> ()
  | Some (k, x, y) ->
      failwith
        (Printf.sprintf "%s: %s and %s differ at event %d: %s | %s" what reference other k x y)

let time f =
  let start = Unix.gettimeofday () in
  let v = f () in
  (v, Unix.gettimeofday () -. start)
