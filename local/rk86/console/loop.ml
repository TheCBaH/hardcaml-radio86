(* {!Rk86_console_core.Loop} on the wall clock. *)
type item = Rk86_console_core.Loop.item =
  | Request of Inject.request
  | Action of Rk86_engine.Session.action

type mem_view = Rk86_console_core.Loop.mem_view = Physical | Cpu
type mem_byte = Rk86_console_core.Loop.mem_byte = Byte of int | Io | Unavailable

let now_ms () = Unix.gettimeofday () *. 1000.

module Make (E : Rk86_engine.Engine.S) = struct
  include Rk86_console_core.Loop.Make (E)

  let create ?tier ?watch ?config ?image ?images ?slice ?adaptive ?budget_ms () =
    create ?tier ?watch ?config ?image ?images ?slice ?adaptive ?budget_ms ~now_ms ()
end
