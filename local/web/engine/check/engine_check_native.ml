module Env = struct
  let args = List.tl (Array.to_list Sys.argv)
  let read file = In_channel.with_open_bin file In_channel.input_all
end

module Check = Rk86_engine_check.Make (Rk86_engine_batched) (Env)

let () = Check.main ()
