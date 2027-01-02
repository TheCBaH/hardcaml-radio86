module Clock = Rk86_clock

type row = {
  field : int option;
  row : int option;
  first : Clock.t;
  last : Clock.t;
  owned : int;
  bursts : int;
  bytes : int;
  cpu : int;
}

type field = {
  field : int option;
  first : Clock.t;
  last : Clock.t;
  rows : int;
  owned : int;
  bursts : int;
  bytes : int;
  cpu : int;
}

type violation = { cycle : Clock.t; what : string }
type out = Row of row | Field of field | Violation of violation
type counts = { owned : int; bursts : int; bytes : int; cpu : int }
type target = { field : int option; row : int option; since : Clock.t }

type t = {
  clocked : Clocked.t;
  hlda : bool;
  known : bool;  (** HLDA has been seen, or the capture began before it could rise *)
  at : Clock.t;  (** The master cycle up to which HLDA time is counted. *)
  target : target option;
  acc : counts;
  sofar : counts * int * Clock.t;  (** The rows so far, their count and the cycle the field began. *)
}

let zero = { owned = 0; bursts = 0; bytes = 0; cpu = 0 }

let init =
  {
    clocked = Clocked.init;
    hlda = false;
    known = true;
    at = Clock.zero;
    target = None;
    acc = zero;
    sofar = (zero, 0, Clock.zero);
  }

let resume = { init with known = false }

let plus (a : counts) (b : counts) : counts =
  {
    owned = a.owned + b.owned;
    bursts = a.bursts + b.bursts;
    bytes = a.bytes + b.bytes;
    cpu = a.cpu + b.cpu;
  }

(* HLDA time up to [cycle] *)
let account t cycle =
  let owned = if t.hlda then Clock.diff cycle t.at else 0 in
  { t with at = cycle; acc = { t.acc with owned = t.acc.owned + owned } }

let retarget t (f : Events.fill) =
  let t = account t f.cycle in
  let closed =
    match t.target with
    | None -> []
    | Some o ->
        [
          Row
            {
              field = o.field;
              row = o.row;
              first = o.since;
              last = f.cycle;
              owned = t.acc.owned;
              bursts = t.acc.bursts;
              bytes = t.acc.bytes;
              cpu = t.acc.cpu;
            };
        ]
  in
  let total, rows, began = t.sofar in
  let total = if t.target = None then total else plus total t.acc in
  let rows = if t.target = None then rows else rows + 1 in
  let moved = match t.target with Some o -> o.field <> f.field | None -> false in
  let ended =
    match t.target with
    | Some o when moved ->
        [
          Field
            {
              field = o.field;
              first = began;
              last = f.cycle;
              rows;
              owned = total.owned;
              bursts = total.bursts;
              bytes = total.bytes;
              cpu = total.cpu;
            };
        ]
    | _ -> []
  in
  let sofar = if moved || t.target = None then (zero, 0, f.cycle) else (total, rows, began) in
  ( { t with target = Some { field = f.field; row = f.row; since = f.cycle }; acc = zero; sofar },
    closed @ ended )

let apply t (e : Events.t) =
  match e with
  | Dma d -> (
      let t = account t d.cycle in
      match d.hlda with
      | Some h ->
          let rise = t.known && h && not t.hlda in
          ( {
              t with
              hlda = h;
              known = true;
              acc = { t.acc with bursts = t.acc.bursts + Bool.to_int rise };
            },
            [] )
      | None -> (t, []))
  | Crtc (Fill f) -> retarget t f
  | Bus (Commit c) -> (
      match c.owner with
      | Some Cpu ->
          let v =
            if t.known && t.hlda then
              [ Violation { cycle = c.cycle; what = "CPU commit while HLDA is high" } ]
            else []
          in
          ({ t with acc = { t.acc with cpu = t.acc.cpu + 1 } }, v)
      | Some Dma ->
          let v =
            if t.hlda || not t.known then []
            else [ Violation { cycle = c.cycle; what = "DMA commit while HLDA is low" } ]
          in
          ({ t with acc = { t.acc with bytes = t.acc.bytes + 1 } }, v)
      | None -> (t, []))
  | _ -> (t, [])

let run t events =
  List.fold_left
    (fun (t, out) e ->
      let t, o = apply t e in
      (t, out @ o))
    (t, []) events

let step t e =
  let clocked, events = Clocked.step t.clocked e in
  run { t with clocked } events

let finish t = run t (Clocked.finish t.clocked)
let settled t = Clocked.is_empty t.clocked
