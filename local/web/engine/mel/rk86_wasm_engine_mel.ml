module Shim = struct
  type handle
  type shim

  external shim : shim = "rk86" [@@mel.scope "globalThis"]
  external roles : shim -> string = "roles" [@@mel.send]

  external create : shim -> int -> int array -> int array -> string -> handle = "create"
  [@@mel.send]

  external set_tier : shim -> handle -> int -> int array -> int = "setTier" [@@mel.send]
  external stage : shim -> handle -> string -> string -> int = "stage" [@@mel.send]
  external keys : shim -> handle -> float -> int -> int -> int -> int = "keys" [@@mel.send]
  external reset : shim -> handle -> float -> int = "reset" [@@mel.send]
  external load : shim -> handle -> float -> int -> int = "load" [@@mel.send]
  external run : shim -> handle -> int -> int -> string = "run" [@@mel.send]
  external hits : shim -> handle -> int = "hits" [@@mel.send]
  external set_break : shim -> handle -> int -> int -> int = "setBreak" [@@mel.send]
  external cycle : shim -> handle -> float = "cycle" [@@mel.send]
  external ram : shim -> handle -> int -> int = "ram" [@@mel.send]
  external rom : shim -> handle -> int -> int = "rom" [@@mel.send]
  external shadowed : shim -> handle -> int = "shadowed" [@@mel.send]
  external seed : shim -> handle -> float -> int = "seed" [@@mel.send]
  external close : shim -> handle -> unit = "close" [@@mel.send]

  let roles () = roles shim
  let create ~tier ~keep ~watch ~image = create shim tier keep watch image
  let set_tier h ~tier ~keep = set_tier shim h tier keep
  let stage h ~image ~sha256 = stage shim h image sha256
  let keys h ~cycle ~low ~high ~modifiers = keys shim h cycle low high modifiers
  let reset h ~cycle = reset shim h cycle
  let load h ~cycle ~index = load shim h cycle index
  let run h ~clocks ~stop = run shim h clocks stop
  let hits h = hits shim h
  let set_break h ~addr ~on = set_break shim h addr on
  let cycle h = cycle shim h
  let ram h address = ram shim h address
  let rom h address = rom shim h address
  let shadowed h = shadowed shim h
  let seed h ~cycle = seed shim h cycle
  let close h = close shim h
end

include Rk86_wasm_engine.Make (Shim)
