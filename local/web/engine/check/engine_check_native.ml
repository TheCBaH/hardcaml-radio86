module Env = struct
  let args = List.tl (Array.to_list Sys.argv)
  let read file = In_channel.with_open_bin file In_channel.input_all
  let now_ms () = Unix.gettimeofday () *. 1000.
end

module Engine = Rk86_engine_batched.Make (struct
  let options = { Rk86_engine_batched.default with test = true }
end)

module Check = Rk86_engine_check.Make (Engine) (Env)

let () = Check.main ()
