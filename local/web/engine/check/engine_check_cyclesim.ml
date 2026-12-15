module Env = struct
  let args = List.tl (Array.to_list Sys.argv)
  let read file = In_channel.with_open_bin file In_channel.input_all
  let caps = { Callscript.all_caps with rom = false; shadow = false }
  let now_ms () = Unix.gettimeofday () *. 1000.
end

module Engine = struct
  include Rk86_engine.Cyclesim_engine

  let seed _ _ = invalid_arg "Cyclesim: no seed"
end

module Check = Rk86_engine_check.Make (Engine) (Env)

let () = Check.main ()
