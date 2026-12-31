module Clock = Rk86_clock

let format = "rk86-samples/2"

type tier = Full | Console
type header = { tier : tier; roles : (string * int) list; watch : int list }

(* the fields of the native library's [Roles] but the clock, with their widths *)
let all_roles =
  [
    ("tick", 1);
    ("rst_in", 1);
    ("a", 16);
    ("dout", 8);
    ("dout_en", 1);
    ("di", 8);
    ("sync", 1);
    ("dbin", 1);
    ("wr_n", 1);
    ("wait", 1);
    ("hlda", 1);
    ("inte", 1);
    ("ready", 1);
    ("hold", 1);
    ("int_req", 1);
    ("acc", 8);
    ("bc", 16);
    ("de", 16);
    ("hl", 16);
    ("sp", 16);
    ("pc", 16);
    ("wz", 16);
    ("z", 1);
    ("s", 1);
    ("p", 1);
    ("c", 1);
    ("ac", 1);
    ("bus_commit", 1);
    ("bus_write", 1);
    ("bus_addr", 16);
    ("bus_data", 8);
    ("bus_owner", 1);
    ("ppi_read", 1);
    ("ppi_write", 1);
    ("ppi_pa", 8);
    ("ppi_pb", 8);
    ("ppi_pc", 8);
    ("hrq", 1);
    ("dack", 4);
    ("tc", 1);
    ("drq", 1);
    ("scan", 1);
    ("scan_field", 16);
    ("scan_row", 7);
    ("scan_line", 4);
    ("scan_column", 8);
    ("scan_char", 7);
    ("scan_attr", 6);
    ("scan_vsp", 1);
    ("scan_lten", 1);
    ("scan_rvv", 1);
    ("scan_hlgt", 1);
    ("scan_cursor", 1);
    ("fill_buf", 1);
    ("fill_field", 16);
    ("fill_row", 7);
    ("frame", 1);
    ("underrun", 1);
    ("unsupported", 4);
  ]

(* what the CRTC, PPI 1 and RESET need: the rest of the machine's state is not sent *)
let console_roles =
  [
    "rst_in";
    "bus_addr";
    "bus_data";
    "ppi_read";
    "ppi_write";
    "ppi_pa";
    "ppi_pb";
    "ppi_pc";
    "scan";
    "scan_field";
    "scan_row";
    "scan_line";
    "scan_column";
    "scan_char";
    "scan_attr";
    "scan_vsp";
    "scan_lten";
    "scan_rvv";
    "scan_hlgt";
    "scan_cursor";
    "fill_buf";
    "fill_field";
    "fill_row";
    "frame";
    "underrun";
    "unsupported";
  ]

let roles = function
  | Full -> all_roles
  | Console -> List.filter (fun (name, _) -> List.mem name console_roles) all_roles

let header ~tier ~watch = { tier; roles = roles tier; watch }

type tag = Scan | Frame | Underrun | Fill | Ppi | Reset | Fetch | Unsupported

let bit : tag -> int = function
  | Scan -> 1
  | Frame -> 2
  | Underrun -> 4
  | Fill -> 8
  | Ppi -> 16
  | Reset -> 32
  | Fetch -> 64
  | Unsupported -> 128

let tags l = List.fold_left (fun s t -> s lor bit t) 0 l
let has set t = set land bit t <> 0

type record = { cycle : Clock.t; tags : int; fetch : int option; values : int array }

type marker =
  | Keys of { applied : Clock.t; keys : int64; modifiers : int }
  | Reset
  | Load_start of { sha256 : string }
  | Load_done of { sha256 : string }

type entry = Record of record | Marker of { cycle : Clock.t; marker : marker }

let entry_cycle = function Record r -> r.cycle | Marker m -> m.cycle

(* wire format: unsigned LEB128 for counts and cycles, little-endian bytes for values *)

let add_varint b n =
  if n < 0 then invalid_arg "Samples: negative number";
  let rec go n =
    if n < 0x80 then Buffer.add_uint8 b n
    else begin
      Buffer.add_uint8 b (n land 0x7f lor 0x80);
      go (n lsr 7)
    end
  in
  go n

let add_varint64 b n =
  let rec go n =
    if Int64.unsigned_compare n 0x80L < 0 then Buffer.add_uint8 b (Int64.to_int n)
    else begin
      Buffer.add_uint8 b (Int64.to_int (Int64.logand n 0x7fL) lor 0x80);
      go (Int64.shift_right_logical n 7)
    end
  in
  go n

let varint_limit = Clock.of_int (1 lsl 28)

(* int64 only for what an int of 32 bits does not hold *)
let add_clock b n =
  if Clock.O.(n < varint_limit) then add_varint b (Clock.to_int n)
  else add_varint64 b (Clock.to_int64 n)

let add_string b s =
  add_varint b (String.length s);
  Buffer.add_string b s

let tier_byte = function Full -> 0 | Console -> 1
let bytes_of width = (width + 7) / 8

let encode_header h =
  let b = Buffer.create 256 in
  Buffer.add_string b format;
  Buffer.add_char b '\n';
  Buffer.add_uint8 b (tier_byte h.tier);
  add_varint b (List.length h.roles);
  List.iter
    (fun (name, width) ->
      add_string b name;
      add_varint b width)
    h.roles;
  add_varint b (List.length h.watch);
  List.iter (fun a -> Buffer.add_uint16_le b a) h.watch;
  Buffer.contents b

(* entry kinds *)
let k_record = 0
let k_marker = 1
let k_end = 2

(* marker kinds *)
let m_keys = 0
let m_reset = 1
let m_load_start = 2
let m_load_done = 3

module Writer = struct
  type t = {
    mutable header : header;
    mutable widths : int array;
    b : Buffer.t;
    mutable start : Clock.t;
    mutable prev : Clock.t;  (** the cycle of the last entry, or the start *)
    mutable recorded : bool;  (** a record at [prev] *)
  }

  let create ?(start = Clock.zero) header =
    if List.exists (fun a -> a < 0 || a > 0xffff) header.watch then
      invalid_arg "Samples.Writer.create: a watched address is not 16 bits";
    let b = Buffer.create 65536 in
    add_clock b start;
    {
      header;
      widths = Array.of_list (List.map snd header.roles);
      b;
      start;
      prev = start;
      recorded = false;
    }

  let header t = encode_header t.header
  let widths header = Array.of_list (List.map snd header.roles)

  (* markers do not depend on the roles, so those not yet in a batch stay *)
  let set_header t header =
    t.header <- header;
    t.widths <- widths header

  let place t cycle ~record =
    if Clock.O.(cycle < t.prev) || (t.recorded && Clock.equal cycle t.prev) then
      invalid_arg
        (Printf.sprintf "Samples.Writer: entry at %s after %s" (Clock.to_string cycle)
           (Clock.to_string t.prev));
    let delta = Clock.delta cycle t.prev in
    t.prev <- cycle;
    t.recorded <- record;
    delta

  let record t (r : record) =
    if Array.length r.values <> Array.length t.widths then
      invalid_arg "Samples.Writer.record: wrong number of values";
    if has r.tags Fetch <> Option.is_some r.fetch then
      invalid_arg "Samples.Writer.record: the fetch tag and the address differ";
    if Option.fold r.fetch ~none:false ~some:(fun a -> a < 0 || a > 0xffff) then
      invalid_arg "Samples.Writer.record: the fetch address is not 16 bits";
    let delta = place t r.cycle ~record:true in
    Buffer.add_uint8 t.b k_record;
    add_clock t.b delta;
    Buffer.add_uint8 t.b r.tags;
    Option.iter (Buffer.add_uint16_le t.b) r.fetch;
    Array.iteri
      (fun i v ->
        let w = t.widths.(i) in
        if v < 0 || v lsr w <> 0 then
          invalid_arg
            (Printf.sprintf "Samples.Writer.record: %d does not fit %s (%d bits)" v
               (fst (List.nth t.header.roles i))
               w);
        for k = 0 to bytes_of w - 1 do
          Buffer.add_uint8 t.b ((v lsr (8 * k)) land 0xff)
        done)
      r.values

  let marker t ~cycle (m : marker) =
    let delta = place t cycle ~record:false in
    Buffer.add_uint8 t.b k_marker;
    add_clock t.b delta;
    match m with
    | Keys { applied; keys; modifiers } ->
        Buffer.add_uint8 t.b m_keys;
        add_clock t.b applied;
        add_varint64 t.b keys;
        add_varint t.b modifiers
    | Reset -> Buffer.add_uint8 t.b m_reset
    | Load_start { sha256 } ->
        Buffer.add_uint8 t.b m_load_start;
        add_string t.b sha256
    | Load_done { sha256 } ->
        Buffer.add_uint8 t.b m_load_done;
        add_string t.b sha256

  let finish t ~end_ =
    if Clock.O.(end_ < t.start || end_ < t.prev) || (t.recorded && Clock.equal end_ t.prev) then
      invalid_arg
        (Printf.sprintf "Samples.Writer.finish: end %s is not after the entries"
           (Clock.to_string end_));
    Buffer.add_uint8 t.b k_end;
    add_clock t.b (Clock.delta end_ t.prev);
    let s = Buffer.contents t.b in
    Buffer.clear t.b;
    add_clock t.b end_;
    t.start <- end_;
    t.prev <- end_;
    t.recorded <- false;
    s
end

module Reader = struct
  exception Bad of string

  let bad fmt = Printf.ksprintf (fun s -> raise (Bad s)) fmt

  type cursor = { s : string; mutable pos : int }

  let byte c =
    if c.pos >= String.length c.s then bad "truncated at byte %d" c.pos;
    let v = Char.code c.s.[c.pos] in
    c.pos <- c.pos + 1;
    v

  let varint64 c =
    let rec go shift acc =
      if shift > 63 then bad "number too long at byte %d" c.pos;
      let v = byte c in
      let acc = Int64.logor acc (Int64.shift_left (Int64.of_int (v land 0x7f)) shift) in
      if v land 0x80 = 0 then acc else go (shift + 7) acc
    in
    go 0 0L

  (* a number of four bytes at most, without Int64; or -1 with the cursor where it was, at [start] *)
  let rec short_from c start shift acc =
    let v = byte c in
    let acc = acc lor ((v land 0x7f) lsl shift) in
    if v land 0x80 = 0 then acc
    else if shift < 21 then short_from c start (shift + 7) acc
    else begin
      c.pos <- start;
      -1
    end

  let short c = short_from c c.pos 0 0
  let out_of_range c = bad "number out of range at byte %d" c.pos

  let varint c =
    let n = short c in
    if n >= 0 then n
    else
      let v = varint64 c in
      if Int64.compare v 0L < 0 || Int64.compare v (Int64.of_int max_int) > 0 then out_of_range c;
      Int64.to_int v

  let wide c =
    let v = varint64 c in
    try Clock.of_int64 v with Invalid_argument _ -> out_of_range c

  let clock c =
    let n = short c in
    if n >= 0 then Clock.of_int n else wide c

  (* the clock the next number of clocks is after [prev] *)
  let after c prev =
    let n = short c in
    try if n >= 0 then Clock.add_int prev n else Clock.add prev (wide c)
    with Invalid_argument _ -> out_of_range c

  let uint16 c =
    let lo = byte c in
    lo lor (byte c lsl 8)

  let string c =
    let n = varint c in
    if n > String.length c.s - c.pos then bad "truncated at byte %d" c.pos;
    let s = String.sub c.s c.pos n in
    c.pos <- c.pos + n;
    s

  let check_roles tier got =
    let expected = roles tier in
    let rec go got want =
      match (got, want) with
      | [], [] -> ()
      | (name, w) :: got, (name', w') :: want when name = name' ->
          if w <> w' then bad "role %s: width %d, expected %d" name w w';
          go got want
      | (name, _) :: _, (name', _) :: _ ->
          if not (List.mem_assoc name expected) then bad "role %s: not a role of the tier" name
          else if not (List.mem_assoc name' got) then bad "role %s: missing" name'
          else bad "role %s: out of order, expected %s" name name'
      | (name, _) :: _, [] -> bad "role %s: not a role of the tier" name
      | [], (name, _) :: _ -> bad "role %s: missing" name
    in
    go got expected

  let header ?(pos = 0) s =
    let c = { s; pos } in
    try
      let id = format ^ "\n" in
      if pos + String.length id > String.length s || String.sub s pos (String.length id) <> id then begin
        (* another version of this format is named as such *)
        let family = String.sub format 0 (String.index format '/' + 1) in
        match String.index_from_opt s (min pos (String.length s)) '\n' with
        | Some stop
          when stop - pos > String.length family && String.sub s pos (String.length family) = family
          ->
            bad "a %s stream: this build reads %s only" (String.sub s pos (stop - pos)) format
        | _ -> bad "not a %s stream" format
      end;
      c.pos <- pos + String.length id;
      let tier = match byte c with 0 -> Full | 1 -> Console | n -> bad "unknown tier %d" n in
      let roles =
        List.init (varint c) (fun _ ->
            let name = string c in
            (name, varint c))
      in
      check_roles tier roles;
      let watch = List.init (varint c) (fun _ -> uint16 c) in
      Ok ({ tier; roles; watch }, c.pos)
    with Bad e -> Error e

  type batch = { start : Clock.t; end_ : Clock.t; next : int }

  let batch h ?(pos = 0) s ~f =
    let c = { s; pos } in
    let sizes = Array.of_list (List.map (fun (_, w) -> bytes_of w) h.roles) in
    let roles = Array.length sizes in
    try
      let start = clock c in
      let rec entries prev =
        match byte c with
        | k when k = k_end ->
            let end_ = after c prev in
            { start; end_; next = c.pos }
        | k when k = k_record ->
            let cycle = after c prev in
            let tags = byte c in
            let fetch = if has tags Fetch then Some (uint16 c) else None in
            let values = Array.make roles 0 in
            for i = 0 to roles - 1 do
              let v = ref 0 in
              for k = 0 to Array.unsafe_get sizes i - 1 do
                v := !v lor (byte c lsl (8 * k))
              done;
              Array.unsafe_set values i !v
            done;
            f (Record { cycle; tags; fetch; values });
            entries cycle
        | k when k = k_marker ->
            let cycle = after c prev in
            let marker =
              match byte c with
              | m when m = m_keys ->
                  let applied = clock c in
                  let keys = varint64 c in
                  Keys { applied; keys; modifiers = varint c }
              | m when m = m_reset -> Reset
              | m when m = m_load_start -> Load_start { sha256 = string c }
              | m when m = m_load_done -> Load_done { sha256 = string c }
              | m -> bad "unknown marker %d" m
            in
            f (Marker { cycle; marker });
            entries cycle
        | k -> bad "unknown entry kind %d at byte %d" k (c.pos - 1)
      in
      Ok (entries start)
    with Bad e -> Error e
end
