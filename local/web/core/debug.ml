module Stop = Rk86_session.Stop

type step_kind = Tstate | Instr | Frame

type stop_report =
  | Target of Stop.t
  | Interrupted of { target : step_kind option; by : Stop.t }
  | Exhausted of { budget : int }
  | Paused

type command = Run of int option | Step of step_kind * int option | Pause

let step_budget = 16_000_000

type active = {
  target : step_kind option;
  stops : Stop.t;
  budget : int option;
  mutable left : int option;
}

type state = Idle | Pausing | Active of active
type t = { mutable breaks : int list; mutable dirty : bool; mutable state : state }

let create () = { breaks = []; dirty = false; state = Idle }
let breaks t = t.breaks

let set_break t addr on =
  if addr < 0 || addr > 0xffff then invalid_arg "Debug.set_break: address out of range";
  let had = List.mem addr t.breaks in
  if on && not had then t.breaks <- List.sort Int.compare (addr :: t.breaks)
  else if (not on) && had then t.breaks <- List.filter (fun a -> a <> addr) t.breaks;
  t.dirty <- true

let kind_stop = function Tstate -> Stop.Tick | Instr -> Stop.Accepted_fetch | Frame -> Stop.Frame

let start t command =
  let begin_ target budget =
    (match budget with Some b when b < 1 -> invalid_arg "Debug.start: budget" | _ -> ());
    let stops = Stop.of_list (Stop.Break :: Option.to_list (Option.map kind_stop target)) in
    t.state <- Active { target; stops; budget; left = budget }
  in
  match command with
  | Run budget -> begin_ None budget
  | Step (kind, budget) -> begin_ (Some kind) (Some (Option.value budget ~default:step_budget))
  | Pause -> t.state <- Pausing

let active t = match t.state with Idle -> false | Pausing | Active _ -> true

module type LOOP = sig
  type t
  type batch

  val also : t -> Stop.t -> unit
  val set_breaks : t -> int list -> unit
  val round : ?limit:int -> t -> batch
  val hits : batch -> Stop.t
  val clocks : batch -> int
end

module Make (L : LOOP) = struct
  let finish t loop report =
    t.state <- Idle;
    L.also loop Stop.none;
    `Stopped report

  let decide a hits =
    let fired = function Some k -> Stop.mem hits (kind_stop k) | None -> false in
    if fired a.target then Some (Target hits)
    else if Stop.mem hits Stop.Break then Some (Interrupted { target = a.target; by = hits })
    else None

  let turn t loop =
    match t.state with
    | Idle -> invalid_arg "Debug.turn: no command"
    | Pausing -> finish t loop Paused
    | Active a -> (
        if t.dirty then begin
          L.set_breaks loop t.breaks;
          t.dirty <- false
        end;
        L.also loop a.stops;
        let batch = L.round ?limit:a.left loop in
        a.left <- Option.map (fun l -> l - L.clocks batch) a.left;
        match decide a (L.hits batch) with
        | Some report -> finish t loop report
        | None -> (
            match (a.left, a.budget) with
            | Some l, Some budget when l <= 0 -> finish t loop (Exhausted { budget })
            | _ -> `More))
end
