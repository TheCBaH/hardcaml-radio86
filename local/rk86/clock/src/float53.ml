(* Stdlib only: the same source for native, js_of_ocaml and Melange. A sum or product past the limit
   rounds to 2^53 or more, so checking the result is enough. *)

type t = float

let limit = 9007199254740991.
let out_of_range () = invalid_arg "Rk86_clock: out of range"
let check r = if r >= 0. && r <= limit then r else out_of_range ()
let zero = 0.
let of_int n = check (float_of_int n)

(* int_of_float wraps on the JavaScript builds *)
let to_int t = if t > float_of_int max_int then out_of_range () else int_of_float t
let add_int t n = check (t +. float_of_int n)
let add a b = check (a +. b)
let mul_int t n = if n < 0 then out_of_range () else check (t *. float_of_int n)

let diff a b =
  let d = a -. b in
  if d > float_of_int max_int || d < float_of_int min_int then out_of_range () else int_of_float d

let delta later earlier = check (later -. earlier)

let capped later now ~cap =
  if later <= now then 0
  else if later -. now < float_of_int cap then int_of_float (later -. now)
  else cap

let compare = Float.compare
let equal = Float.equal

module O = struct
  let ( = ) : t -> t -> bool = ( = )
  let ( <> ) : t -> t -> bool = ( <> )
  let ( < ) : t -> t -> bool = ( < )
  let ( <= ) : t -> t -> bool = ( <= )
  let ( > ) : t -> t -> bool = ( > )
  let ( >= ) : t -> t -> bool = ( >= )
end

(* string_of_float is %.12g *)
let to_string = Printf.sprintf "%.0f"

(* float_of_string takes 1e3, 0x10 and 1_000 *)
let of_string s =
  let rec go i v =
    if v > limit then None
    else if i = String.length s then Some v
    else
      match s.[i] with
      | '0' .. '9' as c -> go (i + 1) ((10. *. v) +. float_of_int (Char.code c - Char.code '0'))
      | _ -> None
  in
  if s = "" then None else go 0 0.

let of_int64 n =
  if Int64.compare n 0L < 0 || Int64.compare n 9007199254740991L > 0 then out_of_range ()
  else Int64.to_float n

let to_int64 = Int64.of_float
