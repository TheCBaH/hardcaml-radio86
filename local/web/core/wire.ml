type t =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Bytes of Bytes.t
  | List of t list
  | Object of (string * t) list

let field name = function Object fields -> List.assoc_opt name fields | _ -> None
let bool = function Bool b -> Some b | _ -> None

let int = function
  | Int n -> Some n
  | Float f when Float.is_integer f && Float.abs f <= 2147483647. -> Some (int_of_float f)
  | _ -> None

let float = function Float f -> Some f | Int n -> Some (float_of_int n) | _ -> None
let string = function String s -> Some s | _ -> None
let bytes = function Bytes b -> Some b | _ -> None
let list = function List l -> Some l | _ -> None

let rec show = function
  | Null -> "null"
  | Bool b -> string_of_bool b
  | Int n -> string_of_int n
  | Float f -> Printf.sprintf "%.3f" f
  | String s -> Printf.sprintf "%S" s
  | Bytes b ->
      let hex i = Printf.sprintf "%02x" (Char.code (Bytes.get b i)) in
      "<" ^ String.concat "" (List.init (Bytes.length b) hex) ^ ">"
  | List l -> "[" ^ String.concat ", " (List.map show l) ^ "]"
  | Object fields ->
      let pair (name, v) = name ^ ": " ^ show v in
      "{" ^ String.concat ", " (List.map pair fields) ^ "}"
