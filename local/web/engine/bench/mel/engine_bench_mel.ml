external args : string array = "rk86Args" [@@mel.scope "globalThis"]
external now_ms : unit -> float = "now" [@@mel.scope "performance"]

module Env = struct
  let args = Array.to_list args
  let now_ms = now_ms
end

module Bench = Rk86_engine_bench.Make (Rk86_wasm_engine_mel) (Env)

let () = Bench.main ()
