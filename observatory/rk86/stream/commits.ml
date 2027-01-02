module Clock = Rk86_clock

type owner = Cpu | Dma

type sample = {
  cycle : Clock.t;
  reset : bool option;
  a : int option;
  dbin : bool option;
  wr_n : bool option;
  commit : bool option;
  write : bool option;
  addr : int option;
  data : int option;
  owner : owner option;
}

type commit = {
  cycle : Clock.t;
  epoch : int;
  write : bool option;
  addr : int option;
  data : int option;
  owner : owner option;
}

type reset = { cycle : Clock.t; epoch : int }

type discarded = {
  cycle : Clock.t;
  epoch : int;
  since : Clock.t;
  write : bool;
  addr : int option;
  why : string;
}

type note = { cycle : Clock.t; msg : string }
type out = Commit of commit | Reset of reset | Discarded of discarded | Note of note
type access = { since : Clock.t; write : bool; addr : int option }

(* the CPU's strobe: idle, active without a commit yet, or active and committed *)
type strobe = Idle | Pending of access | Committed
type t = { epoch : int; last : Clock.t option; in_reset : bool; strobe : strobe }

let init = { epoch = 0; last = None; in_reset = false; strobe = Idle }

(* a strobe already active may have committed: it is taken as committed, so it is never reported as
   discarded *)
let resume t = match t.last with None -> t | Some _ -> { t with strobe = Committed }
let epoch t = t.epoch

let idle t =
  match t with { last = Some _; in_reset = false; strobe = Idle; _ } -> true | _ -> false

let discarded ~cycle ~epoch (a : access) why =
  Discarded { cycle; epoch; since = a.since; write = a.write; addr = a.addr; why }

let step t (s : sample) =
  let outs = ref [] in
  let emit o = outs := o :: !outs in
  let note msg = emit (Note { cycle = s.cycle; msg }) in
  let discard access why = emit (discarded ~cycle:s.cycle ~epoch:t.epoch access why) in
  let reset = s.reset = Some true in
  if s.reset = None then note "RESET is unknown (X or Z)";
  let active = s.dbin = Some true || s.wr_n = Some false in
  let strobe =
    match t.strobe with
    | Idle when active && not reset ->
        Pending { since = s.cycle; write = s.wr_n = Some false; addr = s.a }
    | x -> x
  in
  let strobe =
    match s.commit with
    | None ->
        note "bus_commit is unknown (X or Z)";
        strobe
    | Some false -> strobe
    | Some true ->
        emit
          (Commit
             {
               cycle = s.cycle;
               epoch = t.epoch;
               write = s.write;
               addr = s.addr;
               data = s.data;
               owner = s.owner;
             });
        if s.owner = Some Cpu && strobe <> Idle then Committed else strobe
  in
  let strobe =
    match strobe with
    | Pending p when not active ->
        discard p "the strobe ended without a commit";
        Idle
    | Committed when not active -> Idle
    | x -> x
  in
  let epoch, strobe =
    if reset && not t.in_reset then begin
      (match strobe with Pending p -> discard p "reset" | Idle | Committed -> ());
      let epoch = if t.last = None then t.epoch else t.epoch + 1 in
      emit (Reset { cycle = s.cycle; epoch });
      (epoch, Idle)
    end
    else (t.epoch, strobe)
  in
  ({ epoch; last = Some s.cycle; in_reset = reset; strobe }, List.rev !outs)

let finish ~last t =
  match (t.strobe, t.last) with
  | Pending access, Some _ -> [ discarded ~cycle:last ~epoch:t.epoch access "end of the capture" ]
  | _ -> []

let cycle = function
  | Commit c -> c.cycle
  | Reset r -> r.cycle
  | Discarded d -> d.cycle
  | Note n -> n.cycle

let owner_name = function Cpu -> "cpu" | Dma -> "dma"

module Mem_fold = struct
  module Addr = Map.Make (Int)

  type t = {
    size : int;
    baseline : string;
    written : int option Addr.t;
    lost : bool;  (** a write went to an unknown address *)
  }

  let create ?(size = 0x10000) ?(baseline = "") () =
    if String.length baseline > size then invalid_arg "Mem_fold.create: baseline exceeds size";
    { size; baseline; written = Addr.empty; lost = false }

  let step t = function
    | Commit { write = Some false; _ } | Reset _ | Discarded _ | Note _ -> t
    | Commit { addr = None; _ } -> { t with written = Addr.empty; lost = true }
    | Commit { addr = Some a; data; write; _ } ->
        if a >= t.size then t
        else
          (* a transfer of unknown direction may have written anything *)
          let data = if write = None then None else data in
          { t with written = Addr.add a data t.written }

  let byte t a =
    match Addr.find_opt a t.written with
    | Some v -> v
    | None ->
        if t.lost || a < 0 || a >= String.length t.baseline then None
        else Some (Char.code t.baseline.[a])
end
