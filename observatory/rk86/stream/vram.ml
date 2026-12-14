let base = 0x76d0
let columns = 78
let rows = 30
let size = rows * columns

module Cells = Map.Make (Int)

type write = {
  cycle : Rk86_clock.t;
  epoch : int;
  addr : int;
  row : int;
  column : int;
  data : int option;
  owner : Commits.owner option;
}

type t = { memory : Commits.Mem_fold.t; times : Rk86_clock.t Cells.t }

let init ?ram () = { memory = Commits.Mem_fold.create ?baseline:ram (); times = Cells.empty }

let step t = function
  | Events.Bus o -> (
      let t = { t with memory = Commits.Mem_fold.step t.memory o } in
      match o with
      | Commits.Commit ({ write = Some true; addr = Some a; _ } as c)
        when a >= base && a < base + size ->
          let k = a - base in
          let w =
            {
              cycle = c.cycle;
              epoch = c.epoch;
              addr = a;
              row = k / columns;
              column = k mod columns;
              data = c.data;
              owner = c.owner;
            }
          in
          ({ t with times = Cells.add k c.cycle t.times }, [ w ])
      | _ -> (t, []))
  | _ -> (t, [])

let at t k = Commits.Mem_fold.byte t.memory (base + k)
let byte t ~row ~column = at t ((row * columns) + column)
let written t ~row ~column = Cells.find_opt ((row * columns) + column) t.times
let row t n = Array.init columns (fun column -> byte t ~row:n ~column)

let differences t ~visible (f : Raster.frame) =
  let bytes = Seq.map (at t) (Seq.take size (Seq.ints 0)) in
  let rec go n ~ended bytes found =
    if n >= f.rows then List.rev found
    else
      let d, rest = Dma_feed.decode ~columns:f.columns ~visible bytes in
      let shown = Raster.codes f ~row:n in
      let expected c = if ended then Some 0 else d.codes.(c) in
      let wrong = List.filter (fun c -> shown.(c) <> expected c) (List.init f.columns Fun.id) in
      let found = if wrong = [] then found else (n, wrong) :: found in
      go (n + 1) ~ended:(ended || d.screen_end) rest found
  in
  go 0 ~ended:false bytes []

let text t = List.init rows (fun n -> "|" ^ Raster.line (row t n) ^ "|")
