open Js_of_ocaml
module Wire = Rk86_web_core.Wire

let inj = Js.Unsafe.inject
let host = Js.Unsafe.get Js.Unsafe.global "rk86Host"
let call name args = Js.Unsafe.meth_call host name args

let rec js : Wire.t -> Js.Unsafe.any = function
  | Null -> inj Js.null
  | Bool b -> inj (Js.bool b)
  | Int n -> inj n
  | Float f -> inj (Js.number_of_float f)
  | String s -> inj (Js.string s)
  | Bytes b -> call "bytes" [| inj (Js.bytestring (Bytes.to_string b)) |]
  | List l -> inj (Js.array (Array.of_list (List.map js l)))
  | Object fields ->
      inj (Js.Unsafe.obj (Array.of_list (List.map (fun (name, v) -> (name, js v)) fields)))

(* the page's messages are flat objects *)
let wire message : Wire.t =
  let kind v = Js.to_string (Js.typeof v) in
  let scalar v : Wire.t =
    match kind v with
    | "boolean" -> Bool (Js.to_bool (Js.Unsafe.coerce v))
    | "number" -> Float (Js.float_of_number (Js.Unsafe.coerce v))
    | "string" -> String (Js.to_string (Js.Unsafe.coerce v))
    | _ -> Null
  in
  if kind message = "object" && Js.Opt.test (Js.some message) then
    let field name = (Js.to_string name, scalar (Js.Unsafe.get message name)) in
    Object (List.map field (Array.to_list (Js.to_array (Js.object_keys message))))
  else scalar message

module Host = struct
  let backend = "jsoo"
  let build = Js.to_string (Js.Unsafe.get host "build")
  let now_ms () = Js.float_of_number (call "now" [||])
  let post w = ignore (call "post" [| js w |])
  let defer ms f = ignore (call "defer" [| inj (Js.number_of_float ms); inj (Js.wrap_callback f) |])

  let fetch name k =
    let answer ok data =
      k (if Js.to_bool ok then Ok (Js.to_bytestring data) else Error (Js.to_string data))
    in
    ignore (call "fetch" [| inj (Js.string name); inj (Js.wrap_callback answer) |])
end

module Worker = Rk86_web_core.Worker.Make (Rk86_wasm_engine_jsoo) (Host)

(* only a test gives these *)
let given name = Js.Optdef.to_option (Js.Unsafe.get host name)

let () =
  let live = Option.map Js.to_bool (given "live") in
  let on_round =
    Option.map
      (fun f ~live -> ignore (Js.Unsafe.fun_call f [| inj (Js.bool live) |]))
      (given "onRound")
  in
  let worker = Worker.create ?live ?on_round () in
  let receive message = Worker.receive worker (wire message) in
  ignore (call "listen" [| inj (Js.wrap_callback receive) |])
