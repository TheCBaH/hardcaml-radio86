external args : string array = "rk86Args" [@@mel.scope "globalThis"]
external read : string -> (_[@mel.as "latin1"]) -> string = "readFileSync" [@@mel.module "node:fs"]
external now_ms : unit -> float = "now" [@@mel.scope "performance"]

module Env = struct
  let args = Array.to_list args
  let read = read
  let caps = Callscript.all_caps
  let now_ms = now_ms
end

module Check = Rk86_engine_check.Make (Rk86_wasm_engine_mel) (Env)

let () = Check.main ()
