module Names = Map.Make (String)

type range = { first : int; last : int }
type t = { case : string; counts : (string * int) list; matched : bool; ranges : range list }

let entries = 16
let largest_count = 1_000_000_000_000_000

(* a JSON number of integral value: Jsont.int would also take strings, and truncate *)
let integer =
  let dec meta f =
    if Float.is_integer f && Float.abs f <= float_of_int largest_count then int_of_float f
    else Jsont.Error.msg meta "not an integer in range"
  in
  Jsont.Base.number (Jsont.Base.map ~kind:"integer" ~dec ~enc:float_of_int ())

let range_c =
  Jsont.Object.map ~kind:"range" (fun first last -> { first; last })
  |> Jsont.Object.mem "first" integer ~enc:(fun r -> r.first)
  |> Jsont.Object.mem "last" integer ~enc:(fun r -> r.last)
  |> Jsont.Object.error_unknown |> Jsont.Object.finish

let counts_c =
  Jsont.map ~dec:Names.bindings
    ~enc:(fun l -> Names.of_seq (List.to_seq l))
    (Jsont.Object.as_string_map integer)

(* the members in the order of their names *)
let summary_c =
  Jsont.Object.map ~kind:"summary" (fun case counts matched ranges ->
      { case; counts; matched; ranges })
  |> Jsont.Object.mem "case" Jsont.string ~enc:(fun t -> t.case)
  |> Jsont.Object.mem "counts" counts_c ~enc:(fun t -> t.counts)
  |> Jsont.Object.mem "match" Jsont.bool ~enc:(fun t -> t.matched)
  |> Jsont.Object.mem "ranges" (Jsont.list range_c) ~enc:(fun t -> t.ranges)
  |> Jsont.Object.error_unknown |> Jsont.Object.finish

let is_name s =
  let letter c = c >= 'a' && c <= 'z' in
  s <> ""
  && String.length s <= 40
  && letter s.[0]
  && String.for_all (fun c -> letter c || (c >= '0' && c <= '9') || c = '_') s

let distinct names = List.length (List.sort_uniq String.compare names) = List.length names

let check t =
  let natural max n = n >= 0 && n <= max in
  let range r = natural 0xffff r.first && natural 0xffff r.last && r.first <= r.last in
  let count (name, n) = is_name name && natural largest_count n in
  if not (is_name t.case) then Error "the case is not a name"
  else if List.length t.ranges > entries || not (List.for_all range t.ranges) then
    Error "not at most 16 address ranges"
  else if
    List.length t.counts > entries
    || (not (distinct (List.map fst t.counts)))
    || not (List.for_all count t.counts)
  then Error "not at most 16 named counts"
  else Ok ()

(* jsont keeps the last of repeated members; its generic tree has them all *)
let rec unrepeated : Jsont.json -> bool = function
  | Object (members, _) ->
      distinct (List.map (fun ((name, _), _) -> name) members)
      && List.for_all (fun (_, v) -> unrepeated v) members
  | Array (l, _) -> List.for_all unrepeated l
  | Null _ | Bool _ | Number _ | String _ -> true

let of_string s =
  match Jsont_bytesrw.decode_string Jsont.json s with
  | Ok tree when unrepeated tree -> (
      match Jsont_bytesrw.decode_string summary_c s with
      | Ok t when Result.is_ok (check t) -> Some t
      | _ -> None)
  | _ -> None

let to_string t =
  Result.bind (check t) (fun () ->
      Result.map (fun s -> s ^ "\n") (Jsont_bytesrw.encode_string summary_c t))

let rec make_dir d =
  if not (Sys.file_exists d) then (
    make_dir (Filename.dirname d);
    Sys.mkdir d 0o755)

let write ~out t =
  Result.bind (to_string t) (fun line ->
      let dir = Filename.concat (Filename.concat out "rk86") "summary" in
      try
        make_dir dir;
        Out_channel.with_open_bin
          (Filename.concat dir (t.case ^ ".json"))
          (fun oc -> output_string oc line);
        Ok ()
      with Sys_error e -> Error e)
