open Js_of_ocaml

module Shim = struct
  type handle = int

  let call name args = Js.Unsafe.meth_call (Js.Unsafe.get Js.Unsafe.global "rk86") name args
  let arg = Js.Unsafe.inject
  let bytes s = arg (Js.bytestring s)
  let roles () = Js.to_bytestring (call "roles" [||])

  let create ~tier ~keep ~watch ~image =
    call "create" [| arg tier; arg (Js.array keep); arg (Js.array watch); bytes image |]

  let set_tier h ~tier ~keep = call "setTier" [| arg h; arg tier; arg (Js.array keep) |]
  let stage h ~image ~sha256 = call "stage" [| arg h; bytes image; bytes sha256 |]

  let keys h ~cycle ~low ~high ~modifiers =
    call "keys" [| arg h; arg cycle; arg low; arg high; arg modifiers |]

  let reset h ~cycle = call "reset" [| arg h; arg cycle |]
  let load h ~cycle ~index = call "load" [| arg h; arg cycle; arg index |]
  let run h ~clocks ~stop = Js.to_bytestring (call "run" [| arg h; arg clocks; arg stop |])
  let hits h = call "hits" [| arg h |]
  let set_break h ~addr ~on = call "setBreak" [| arg h; arg addr; arg on |]
  let cycle h = call "cycle" [| arg h |]
  let ram h address = call "ram" [| arg h; arg address |]
  let rom h address = call "rom" [| arg h; arg address |]
  let shadowed h = call "shadowed" [| arg h |]
  let seed h ~cycle = call "seed" [| arg h; arg cycle |]
  let close h = call "close" [| arg h |]
end

include Rk86_wasm_engine.Make (Shim)
