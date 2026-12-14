type kind = Watched_fetch | Ppi_read
type t = int

let bit = function Watched_fetch -> 1 | Ppi_read -> 2
let none = 0
let of_list = List.fold_left (fun s k -> s lor bit k) none
let mem t k = t land bit k <> 0
