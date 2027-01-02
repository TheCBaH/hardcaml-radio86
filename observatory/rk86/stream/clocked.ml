type t = Events.t list (* the commits held, newest first *)

let init = []
let is_empty = function [] -> true | _ :: _ -> false

let step held (e : Events.t) =
  match e with
  | Cpu _ -> (held, [ e ])
  | _ -> (
      let later h = Rk86_clock.O.(Events.cycle h < Events.cycle e) in
      let ready, held = List.partition later held in
      let ready = List.rev ready in
      match e with Bus (Commit _) -> (e :: held, ready) | _ -> (held, ready @ [ e ]))

let finish = List.rev
