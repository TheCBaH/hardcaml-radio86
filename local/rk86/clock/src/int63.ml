type t = int

let () = assert (Sys.int_size >= 63)
let out_of_range () = invalid_arg "Rk86_clock: out of range"
let check r = if r < 0 then out_of_range () else r
let zero = 0
let of_int = check
let to_int t = t
let add_int t n = check (t + n)
let add = add_int
let mul_int t n = if n < 0 || (n > 0 && t > max_int / n) then out_of_range () else t * n
let diff a b = a - b
let delta later earlier = check (later - earlier)

let capped later now ~cap =
  if later <= now then 0 else if later - now < cap then later - now else cap

let compare = Int.compare
let equal = Int.equal

module O = struct
  let ( = ) : t -> t -> bool = ( = )
  let ( <> ) : t -> t -> bool = ( <> )
  let ( < ) : t -> t -> bool = ( < )
  let ( <= ) : t -> t -> bool = ( <= )
  let ( > ) : t -> t -> bool = ( > )
  let ( >= ) : t -> t -> bool = ( >= )
end

let to_string = string_of_int

let of_string s =
  let rec go i v =
    if i = String.length s then Some v
    else
      match s.[i] with
      | '0' .. '9' as c ->
          let d = Char.code c - Char.code '0' in
          if v > (max_int - d) / 10 then None else go (i + 1) ((10 * v) + d)
      | _ -> None
  in
  if s = "" then None else go 0 0

let of_int64 n =
  if Int64.compare n 0L < 0 || Int64.compare n (Int64.of_int max_int) > 0 then out_of_range ()
  else Int64.to_int n

let to_int64 = Int64.of_int
