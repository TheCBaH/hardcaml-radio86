module Env = struct
  let args = List.tl (Array.to_list Sys.argv)
  let now_ms () = Unix.gettimeofday () *. 1000.
end

module Bench = Rk86_engine_bench.Make (Rk86_engine_batched) (Env)

let () = Bench.main ()
