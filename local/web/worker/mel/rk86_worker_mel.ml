module Wire = Rk86_web_core.Wire

type host
type js

external host : host = "rk86Host" [@@mel.scope "globalThis"]
external build : host -> string = "build" [@@mel.get]
external now : host -> float = "now" [@@mel.send]
external post : host -> js -> unit = "post" [@@mel.send]
external bytes : host -> string -> js = "bytes" [@@mel.send]
external defer : host -> float -> ((unit -> unit)[@mel.uncurry]) -> unit = "defer" [@@mel.send]
external listen : host -> ((js -> unit)[@mel.uncurry]) -> unit = "listen" [@@mel.send]

external fetch : host -> string -> ((bool -> string -> unit)[@mel.uncurry]) -> unit = "fetch"
[@@mel.send]

(* only a test gives these *)
external live : host -> bool option = "live" [@@mel.get] [@@mel.return undefined_to_opt]
external counted : host -> js option = "onRound" [@@mel.get] [@@mel.return undefined_to_opt]
external on_round : host -> bool -> unit = "onRound" [@@mel.send]
external inj : 'a -> js = "%identity"
external as_bool : js -> bool = "%identity"
external as_float : js -> float = "%identity"
external as_string : js -> string = "%identity"
external as_object : js -> js Js.Dict.t Js.nullable = "%identity"

let rec js : Wire.t -> js = function
  | Null -> inj Js.null
  | Bool b -> inj b
  | Int n -> inj n
  | Float f -> inj f
  | String s -> inj s
  | Bytes b -> bytes host (Bytes.to_string b)
  | List l -> inj (Array.of_list (List.map js l))
  | Object fields ->
      let o = Js.Dict.empty () in
      List.iter (fun (name, v) -> Js.Dict.set o name (js v)) fields;
      inj o

(* the page's messages are flat objects *)
let wire message : Wire.t =
  let scalar v : Wire.t =
    match Js.typeof v with
    | "boolean" -> Bool (as_bool v)
    | "number" -> Float (as_float v)
    | "string" -> String (as_string v)
    | _ -> Null
  in
  match (Js.typeof message, Js.Nullable.toOption (as_object message)) with
  | "object", Some o ->
      let field (name, v) = (name, scalar v) in
      Object (List.map field (Array.to_list (Js.Dict.entries o)))
  | _ -> scalar message

module Host = struct
  let backend = "melange"
  let build = build host
  let now_ms () = now host
  let post w = post host (js w)
  let defer ms f = defer host ms f
  let fetch name k = fetch host name (fun ok data -> k (if ok then Ok data else Error data))
end

module Worker = Rk86_web_core.Worker.Make (Rk86_wasm_engine_mel) (Host)

let () =
  let on_round = Option.map (fun (_ : js) ~live -> on_round host live) (counted host) in
  let worker = Worker.create ?live:(live host) ?on_round () in
  listen host (fun message -> Worker.receive worker (wire message))
