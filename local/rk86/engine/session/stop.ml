type kind = Watched_fetch | Ppi_read | Accepted_fetch | Break | Tick | Frame
type t = int

let bit = function
  | Watched_fetch -> 0x01
  | Ppi_read -> 0x02
  | Accepted_fetch -> 0x04
  | Break -> 0x08
  | Tick -> 0x10
  | Frame -> 0x20

let all = [ Watched_fetch; Ppi_read; Accepted_fetch; Break; Tick; Frame ]
let none = 0
let of_list = List.fold_left (fun s k -> s lor bit k) none
let mem t k = t land bit k <> 0
let union = ( lor )
let to_int t = t

let of_int n =
  if n < 0 || n > of_list all then invalid_arg (Printf.sprintf "Stop.of_int: %d" n);
  n
