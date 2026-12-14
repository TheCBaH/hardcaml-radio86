open Js_of_ocaml

module Env = struct
  let args =
    Js.Unsafe.get Js.Unsafe.global "rk86Args"
    |> Js.to_array |> Array.map Js.to_string |> Array.to_list

  let now_ms () = Js.Unsafe.meth_call (Js.Unsafe.get Js.Unsafe.global "performance") "now" [||]
end

module Bench = Rk86_engine_bench.Make (Rk86_wasm_engine_jsoo) (Env)

let () = Bench.main ()
