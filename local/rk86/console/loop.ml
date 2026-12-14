(* {!Rk86_console_core.Loop} on the wall clock. *)
type item = Rk86_console_core.Loop.item =
  | Request of Inject.request
  | Action of Rk86_engine.Session.action

let now_ms () = Unix.gettimeofday () *. 1000.

module Make (E : Rk86_engine.Engine.S) = struct
  include Rk86_console_core.Loop.Make (E)

  let create ?tier ?watch ?config ?image ?images ?slice ?adaptive ?budget_ns () =
    create ?tier ?watch ?config ?image ?images ?slice ?adaptive ?budget_ns ~now_ms ()
end
