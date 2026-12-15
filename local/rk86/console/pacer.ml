(* {!Rk86_console_core.Pacer} on the wall clock. *)
include Rk86_console_core.Pacer

let monotonic () =
  let last = ref 0. in
  fun () ->
    last := Float.max !last (Unix.gettimeofday () *. 1000.);
    !last

let create ?now ?(sleep = fun ms -> Unix.sleepf (ms /. 1000.)) =
  let now = match now with Some f -> f | None -> monotonic () in
  create ~now ~sleep
