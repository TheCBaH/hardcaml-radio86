open Js_of_ocaml

module Env = struct
  let args =
    Js.Unsafe.get Js.Unsafe.global "rk86Args"
    |> Js.to_array |> Array.map Js.to_string |> Array.to_list

  let read file = In_channel.with_open_bin file In_channel.input_all
  let caps = Callscript.all_caps
  let now_ms () = Js.Unsafe.meth_call (Js.Unsafe.get Js.Unsafe.global "performance") "now" [||]
end

module Check = Rk86_engine_check.Make (Rk86_wasm_engine_jsoo) (Env)

let () = Check.main ()
