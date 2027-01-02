module Clock = Rk86_clock

type row = {
  field : int option;
  row : int option;
  first : Clock.t;
  last : Clock.t;
  bytes : int option list;
  underrun : bool;
}

type decoded = { codes : int option array; controls : (int * int) list; screen_end : bool }

let field_attribute b = b land 0xc0 = 0x80
let end_code b = b land 0xfc = 0xf0

let decode ~columns ~visible bytes =
  let codes = Array.make columns None in
  let next s = match s () with Seq.Nil -> None | Seq.Cons (b, rest) -> Some (b, rest) in
  (* [ended]: the rest of the row is blank, though it is still fetched *)
  let rec go column ~ended ~screen_end controls s =
    let stop s = ({ codes; controls = List.rev controls; screen_end }, s) in
    if column >= columns then stop s
    else
      match next s with
      | None -> stop s
      | Some (b, s) -> (
          let shown c = codes.(column) <- (if ended then Some 0 else c) in
          let on ?(ended = ended) ?(screen_end = screen_end) controls s =
            go (column + 1) ~ended ~screen_end controls s
          in
          match b with
          | Some a when field_attribute a -> (
              let controls = (column, a) :: controls in
              if visible then (
                shown (Some 0);
                on controls s)
              else
                match next s with
                | None -> stop s
                | Some (c, s) ->
                    shown (Option.map (fun c -> c land 0x7f) c);
                    on controls s)
          | Some e when end_code e ->
              codes.(column) <- Some 0;
              if ended then on controls s
              else on ~ended:true ~screen_end:(e land 2 <> 0) ((column, e) :: controls) s
          | Some c when c >= 0xc0 ->
              shown (Some 0);
              on controls s
          | c ->
              shown c;
              on controls s)
  in
  go 0 ~ended:false ~screen_end:false [] bytes

type why = Underrun | Screen_ended | Not_fed | Display_off

type report = {
  field : int option;
  cycle : Clock.t;
  rows : int;
  matched : int;
  controls : (int * (int * int) list) list;
  explained : (int * why) list;
  mismatched : (int * int list) list;
}

let why_name = function
  | Underrun -> "underrun"
  | Screen_ended -> "screen ended"
  | Not_fed -> "not fed"
  | Display_off -> "display off"

(* what the CPU's writes say of the CRTC: the parameters of Reset still expected, the attribute mode
   and whether the display is on, and was off since the last frame *)
type crtc = { expected : int; visible : bool; on : bool; was_off : bool }

type group = {
  target : Events.fill option;
  since : Clock.t;
  fed : (Clock.t * int option) list;  (** (cycle, byte), newest first *)
  starved : bool;
}

type t = {
  clocked : Clocked.t;
  dack : int option;
  crtc : crtc;
  group : group;
  closed : row list;  (** not yet compared, newest first *)
  cut : int option;  (** the field whose fill was under way when the feed started, until one later *)
}

let empty target since = { target; since; fed = []; starved = false }

let init =
  {
    clocked = Clocked.init;
    dack = Some 0;
    crtc = { expected = 0; visible = false; on = false; was_off = true };
    group = empty None Clock.zero;
    closed = [];
    cut = None;
  }

(* the channel's DACK is not known before the handshake says *)
let resume t =
  let cut = match t.group.target with Some f -> f.field | None -> t.cut in
  { init with dack = None; cut }

(* the field number has 16 bits and wraps *)
let covers t (f : Raster.frame) =
  match (t.cut, f.field) with Some cut, Some n -> (cut - n) land 0xffff >= 0x8000 | _ -> true

let row_of (g : group) =
  let field, row = match g.target with Some f -> (f.field, f.row) | None -> (None, None) in
  let first, last =
    match (g.fed, List.rev g.fed) with
    | (last, _) :: _, (first, _) :: _ -> (first, last)
    | _ -> (g.since, g.since)
  in
  { field; row; first; last; bytes = List.rev_map snd g.fed; underrun = g.starved }

let close t =
  if t.group.target = None && t.group.fed = [] then (t, [])
  else
    let r = row_of t.group in
    ({ t with closed = r :: t.closed }, [ r ])

let command c ~a0 data =
  if a0 then
    match data lsr 5 with
    | 0 -> { c with expected = 4; on = false; was_off = true }
    | 1 -> { c with expected = 0; on = true }
    | 2 -> { c with expected = 0; on = false; was_off = true }
    | _ -> { c with expected = 0 }
  else if c.expected = 0 then c
  else
    let c = { c with expected = c.expected - 1 } in
    if c.expected = 0 then { c with visible = data land 0x40 <> 0 } else c

let one t (e : Events.t) =
  match e with
  | Bus (Commit { owner = Some Dma; write = Some false; cycle; data; _ })
    when Option.fold t.dack ~none:false ~some:(fun d -> d land 4 <> 0) ->
      ({ t with group = { t.group with fed = (cycle, data) :: t.group.fed } }, [])
  | Bus (Commit { owner = Some Cpu; write = Some true; addr = Some a; data = Some d; _ })
    when a land 0xe000 = 0xc000 ->
      ({ t with crtc = command t.crtc ~a0:(a land 1 = 1) d }, [])
  | Bus (Reset _) ->
      let t, out = close t in
      ({ t with group = empty None Clock.zero; crtc = init.crtc; dack = Some 0 }, out)
  | Dma d -> ({ t with dack = d.dack }, [])
  | Crtc (Fill f) ->
      let t, out = close t in
      ({ t with group = empty (Some f) f.cycle }, out)
  | Crtc (Underrun f) -> (
      match t.group.target with
      | Some g when g.field = f.field && g.row = f.row ->
          ({ t with group = { t.group with starved = true } }, [])
      | _ -> (t, []))
  | _ -> (t, [])

let many t l =
  let t, out =
    List.fold_left
      (fun (t, out) e ->
        let t, o = one t e in
        (t, List.rev_append o out))
      (t, []) l
  in
  (t, List.rev out)

let step t e =
  let clocked, ready = Clocked.step t.clocked e in
  many { t with clocked } ready

let finish t =
  let t, out = many { t with clocked = Clocked.init } (Clocked.finish t.clocked) in
  let t, last = close t in
  ({ t with group = empty None Clock.zero }, out @ last)

let visible t = t.crtc.visible
let settled t = Clocked.is_empty t.clocked

let compare t (f : Raster.frame) =
  let of_field (r : row) = r.field = f.field in
  (* the group still being filled is the last of its row *)
  let groups = row_of t.group :: t.closed in
  let find n = List.find_opt (fun (r : row) -> of_field r && r.row = Some n) groups in
  let blank shown = Array.for_all (( = ) (Some 0)) shown in
  let rec go n ~starved ~ended matched controls explained mismatched =
    if n >= f.rows then
      {
        field = f.field;
        cycle = f.cycle;
        rows = f.rows;
        matched;
        controls = List.rev controls;
        explained = List.rev explained;
        mismatched = List.rev mismatched;
      }
    else
      let shown = Raster.codes f ~row:n and group = find n in
      let starved = starved || Option.fold group ~none:false ~some:(fun (r : row) -> r.underrun) in
      let differ expected =
        List.filter (fun c -> shown.(c) <> expected c) (List.init f.columns Fun.id)
      in
      let next ?(ended = ended) ?(matched = matched) ?(controls = controls) ?(explained = explained)
          ?(mismatched = mismatched) () =
        go (n + 1) ~starved ~ended matched controls explained mismatched
      in
      let without why =
        if blank shown then next ~explained:((n, why) :: explained) ()
        else next ~mismatched:((n, differ (fun _ -> Some 0)) :: mismatched) ()
      in
      if starved then without Underrun
      else if ended then without Screen_ended
      else
        match group with
        | None -> without (if t.crtc.was_off then Display_off else Not_fed)
        | Some g -> (
            let d, _ = decode ~columns:f.columns ~visible:t.crtc.visible (List.to_seq g.bytes) in
            match differ (fun c -> d.codes.(c)) with
            | [] ->
                let controls = if d.controls = [] then controls else (n, d.controls) :: controls in
                next ~ended:d.screen_end ~matched:(matched + 1) ~controls ()
            | _ when t.crtc.was_off && blank shown ->
                next ~explained:((n, Display_off) :: explained) ()
            | columns -> next ~mismatched:((n, columns) :: mismatched) ())
  in
  let report = go 0 ~starved:false ~ended:false 0 [] [] [] in
  let after (r : row) = match (r.field, f.field) with Some a, Some b -> a > b | _ -> false in
  let crtc = { t.crtc with was_off = not t.crtc.on } in
  let cut = if covers t f then None else t.cut in
  ({ t with closed = List.filter after t.closed; crtc; cut }, report)
