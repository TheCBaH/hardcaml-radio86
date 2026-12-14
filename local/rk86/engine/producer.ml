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
let i_dout = ix "dout"
let i_dout_en = ix "dout_en"
let i_a = ix "a"
let i_commit = ix "bus_commit"
let i_ppi_read = ix "ppi_read"
let i_ppi_write = ix "ppi_write"
let i_scan = ix "scan"
let i_frame = ix "frame"
let i_underrun = ix "underrun"
let i_fill = [| ix "fill_buf"; ix "fill_field"; ix "fill_row" |]

type t = {
  header : Samples.header;
  writer : Samples.Writer.t;
  keep : int array;  (** the dense index of each role of the tier *)
  prev : int array;
  mutable started : bool;
  mutable fetched : int option;
  mutable read : bool;
}

let create ?start (header : Samples.header) =
  {
    header;
    writer = Samples.Writer.create ?start header;
    keep = Array.of_list (List.map (fun (n, _) -> ix n) header.roles);
    prev = Array.make (List.length dense_roles) 0;
    started = false;
    fetched = None;
    read = false;
  }

let header t = t.header
let header_bytes t = Samples.Writer.header t.writer

let observe t ~cycle (d : int array) =
  let high i = d.(i) <> 0 in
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
  let reset = differs i_rst in
  let fill = Array.exists differs i_fill in
  let strobes = scan || frame || underrun || ppi || fetched <> None in
  let send =
    (not t.started) || reset || strobes || fill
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
          ]
    in
    let tags = Samples.tags tags in
    Samples.Writer.record t.writer
      { cycle; tags; fetch = fetched; values = Array.map (fun i -> d.(i)) t.keep }
  end;
  Array.blit d 0 t.prev 0 (Array.length d);
  t.started <- true;
  t.fetched <- fetched;
  t.read <- ppi_read

let marker t ~cycle m = Samples.Writer.marker t.writer ~cycle m

let stopped t stop =
  (Stop.mem stop Watched_fetch && t.fetched <> None) || (Stop.mem stop Ppi_read && t.read)

let finish t ~end_ = Samples.Writer.finish t.writer ~end_
