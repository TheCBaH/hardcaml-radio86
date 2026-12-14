module Clock = Rk86_clock

(* The table of MAME's radio86 (mamedev/mame src/mame/ussr/radio86.cpp, INPUT_PORTS radio86: LINE0-7
   are the scan lines and their bits the rows, bits 5-7 of LINE8 the modifiers). A key that types a
   character is named by the one it types in Latin without a modifier, the others by what they are. *)
let matrix =
  [|
    [| "home"; "clear"; "esc"; "f1"; "f2"; "f3"; "f4"; "f5" |];
    [| "tab"; "lf"; "enter"; "bksp"; "left"; "up"; "right"; "down" |];
    [| "0"; "1"; "2"; "3"; "4"; "5"; "6"; "7" |];
    [| "8"; "9"; ":"; ";"; ","; "-"; "."; "/" |];
    [| "@"; "A"; "B"; "C"; "D"; "E"; "F"; "G" |];
    [| "H"; "I"; "J"; "K"; "L"; "M"; "N"; "O" |];
    [| "P"; "Q"; "R"; "S"; "T"; "U"; "V"; "W" |];
    [| "X"; "Y"; "Z"; "["; "\\"; "]"; "^"; "space" |];
  |]

let modifiers = [| "shift"; "ctrl"; "ruslat" |]

type out =
  | Down of { cycle : Clock.t; key : string }
  | Up of { cycle : Clock.t; key : string; since : Clock.t; reads : int }
  | Scans of { first : Clock.t; last : Clock.t; reads : int; single : int; held : string list }

type seen = { since : Clock.t; reads : int }

type t = {
  down : (string * seen) list;
  reads : int;
  single : int;
  first : Clock.t option;
  last : Clock.t;
}

let init = { down = []; reads = 0; single = 0; first = None; last = Clock.zero }

(* [key] is seen [now] or not, by a read at [cycle] *)
let observe t ~cycle key now =
  match (List.assoc_opt key t.down, now) with
  | None, true ->
      ({ t with down = (key, { since = cycle; reads = 1 }) :: t.down }, [ Down { cycle; key } ])
  | Some s, true ->
      ({ t with down = (key, { s with reads = s.reads + 1 }) :: List.remove_assoc key t.down }, [])
  | Some s, false ->
      ( { t with down = List.remove_assoc key t.down },
        [ Up { cycle; key; since = s.since; reads = s.reads } ] )
  | None, false -> (t, [])

let low data bit = data land (1 lsl bit) = 0
let lines pa = List.filter (fun n -> low pa n) (List.init 8 Fun.id)

let step t (e : Events.t) =
  match e with
  | Ppi { write = false; port = Some 1; data = Some data; pa = Some pa; cycle; _ } ->
      let selected = lines pa in
      let t =
        {
          t with
          reads = t.reads + 1;
          single = t.single + Bool.to_int (List.length selected = 1);
          first = (match t.first with None -> Some cycle | s -> s);
          last = cycle;
        }
      in
      let each (t, out) n =
        let rows = List.init 8 Fun.id in
        match selected with
        | [ _ ] ->
            List.fold_left
              (fun (t, out) r ->
                let t, o = observe t ~cycle matrix.(n).(r) (low data r) in
                (t, out @ o))
              (t, out) rows
        | _ when data = 0xff ->
            List.fold_left
              (fun (t, out) r ->
                let t, o = observe t ~cycle matrix.(n).(r) false in
                (t, out @ o))
              (t, out) rows
        | _ -> (t, out)
      in
      List.fold_left each (t, []) selected
  | Ppi { write = false; port = Some 2; data = Some data; cycle; _ } ->
      let t, out = (ref t, ref []) in
      Array.iteri
        (fun k key ->
          let t', o = observe !t ~cycle key (low data (5 + k)) in
          t := t';
          out := !out @ o)
        modifiers;
      (!t, !out)
  | _ -> (t, [])

let finish t =
  match t.first with
  | None -> (t, [])
  | Some first ->
      ( { t with first = None },
        [
          Scans
            {
              first;
              last = t.last;
              reads = t.reads;
              single = t.single;
              held = List.sort compare (List.map fst t.down);
            };
        ] )
