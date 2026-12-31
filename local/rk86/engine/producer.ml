module Samples = Rk86_observe.Samples
module Observe = Rk86_observe.Observe
module Clock = Rk86_clock

let dense_roles = Samples.roles Samples.Full

let ix name =
  match List.find_index (fun (n, _) -> n = name) dense_roles with
  | Some i -> i
  | None -> invalid_arg ("Rk86_engine.Producer: no role " ^ name)

let i_rst = ix "rst_in"
let i_tick = ix "tick"
let i_sync = ix "sync"
let i_dbin = ix "dbin"
let i_dout = ix "dout"
let i_dout_en = ix "dout_en"
let i_a = ix "a"
let i_commit = ix "bus_commit"
let i_ppi_read = ix "ppi_read"
let i_ppi_write = ix "ppi_write"
let i_scan = ix "scan"
let i_frame = ix "frame"
let i_underrun = ix "underrun"
let i_unsupported = ix "unsupported"
let i_fill = [| ix "fill_buf"; ix "fill_field"; ix "fill_row" |]

(* the opcode fetch in progress, from its SYNC to the clock that accepts it *)
type phase = Idle | Latched of int | Dbin_seen of int

type t = {
  mutable header : Samples.header;
  writer : Samples.Writer.t;
  mutable keep : int array;  (** the dense index of each role of the tier *)
  prev : int array;
  mutable started : bool;
  mutable force : bool;  (** send the next clock whatever the tier's rules *)
  mutable fetched : int option;
  mutable read : bool;
  mutable phase : phase;
  breaks : (int, unit) Hashtbl.t;
  mutable fired : Stop.t;
}

let keep (header : Samples.header) = Array.of_list (List.map (fun (n, _) -> ix n) header.roles)

let create ?start (header : Samples.header) =
  {
    header;
    writer = Samples.Writer.create ?start header;
    keep = keep header;
    prev = Array.make (List.length dense_roles) 0;
    started = false;
    force = false;
    fetched = None;
    read = false;
    phase = Idle;
    breaks = Hashtbl.create 8;
    fired = Stop.none;
  }

let header t = t.header
let header_bytes t = Samples.Writer.header t.writer

let set_tier t tier =
  if tier <> t.header.tier then begin
    let header = Samples.header ~tier ~watch:t.header.watch in
    t.header <- header;
    t.keep <- keep header;
    Samples.Writer.set_header t.writer header;
    t.force <- true
  end

let advance t d =
  let high i = d.(i) <> 0 in
  if high i_rst then begin
    t.phase <- Idle;
    None
  end
  else if not (high i_tick) then None
  else if high i_sync then begin
    t.phase <- (if high i_dout_en && d.(i_dout) = 0xa2 then Latched d.(i_a) else Idle);
    None
  end
  else
    match t.phase with
    | Latched a when high i_dbin ->
        t.phase <- Dbin_seen a;
        None
    | Dbin_seen a when not (high i_dbin) ->
        t.phase <- Idle;
        Some a
    | _ -> None

let observe t ~cycle (d : int array) =
  let high i = d.(i) <> 0 in
  let accepted = advance t d in
  let differs i = t.started && d.(i) <> t.prev.(i) in
  let fetched =
    if high i_dout_en then
      match Observe.fetch ~tick:(high i_tick) ~sync:(high i_sync) ~dout:d.(i_dout) ~a:d.(i_a) with
      | Some a when List.mem a t.header.watch -> Some a
      | _ -> None
    else None
  in
  let scan = high i_scan and frame = high i_frame and underrun = high i_underrun in
  let ppi_read = high i_ppi_read in
  let ppi = ppi_read || high i_ppi_write in
  let unsupported = high i_unsupported in
  let reset = differs i_rst in
  let fill = Array.exists differs i_fill in
  let strobes = scan || frame || underrun || ppi || unsupported || fetched <> None in
  let send =
    t.force || (not t.started) || reset || strobes || fill
    ||
    match t.header.tier with
    | Samples.Console -> false
    | Full ->
        high i_commit
        ||
        let rec any i = i < Array.length d && (differs i || any (i + 1)) in
        any 0
  in
  if send then begin
    let tags =
      List.filter_map
        (fun (on, tag) -> if on then Some tag else None)
        Samples.
          [
            (scan, Scan);
            (frame, Frame);
            (underrun, Underrun);
            (fill, Fill);
            (ppi, Ppi);
            (reset, Reset);
            (fetched <> None, Fetch);
            (unsupported, Unsupported);
          ]
    in
    let tags = Samples.tags tags in
    Samples.Writer.record t.writer
      { cycle; tags; fetch = fetched; values = Array.map (fun i -> d.(i)) t.keep }
  end;
  Array.blit d 0 t.prev 0 (Array.length d);
  t.started <- true;
  t.force <- false;
  t.fetched <- fetched;
  t.read <- ppi_read;
  t.fired <-
    Stop.of_list
      (List.filter_map
         (fun (on, kind) -> if on then Some kind else None)
         Stop.
           [
             (fetched <> None, Watched_fetch);
             (ppi_read, Ppi_read);
             (accepted <> None, Accepted_fetch);
             (Option.fold ~none:false ~some:(Hashtbl.mem t.breaks) accepted, Break);
             (high i_tick, Tick);
             (frame, Frame);
           ])

let marker t ~cycle m = Samples.Writer.marker t.writer ~cycle m
let hits t stop = Stop.of_int (Stop.to_int t.fired land Stop.to_int stop)
let stopped t stop = Stop.to_int (hits t stop) <> 0

let set_break t addr on =
  if addr < 0 || addr > 0xffff then invalid_arg "Rk86_engine.set_break";
  if on then Hashtbl.replace t.breaks addr () else Hashtbl.remove t.breaks addr

let finish t ~end_ = Samples.Writer.finish t.writer ~end_
