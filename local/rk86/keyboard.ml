(* The RK86 keyboard: eight scan lines, driven by port A of PPI 1, cross eight rows read on port B,
   and three modifier keys have inputs of their own on port C. All are active low: a 0 selects a line,
   and a key that is down pulls its row low while its line is selected. Ghosting is not modelled.

   The table is that of MAME's radio86 (mamedev/mame src/mame/ussr/radio86.cpp at ccc8b7d, INPUT_PORTS
   radio86: LINE0-7 are the scan lines and their bits the rows, bits 5-7 of LINE8 the modifiers).
   Emu80's (vpyk/emu80v4 6b19c0d, src/RkKeyboard.h, m_keyMatrix and m_ctrlKeyMatrixRk, which
   dist/rk86/rk86.conf selects with RkKeyboard) agrees with it. A key that types a character is named
   by the one it types in Latin without a modifier, the others by what they are: clear (STR), esc
   (AR2), lf (PS), enter (VK), bksp (ZB), shift (SS), ctrl (US) and ruslat (RUS/LAT). *)
open Hardcaml
open Signal
module Stimulus = I8080_rtl.Stimulus

(* by scan line, then row *)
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

(* from bit 0 of {!Keys.modifiers}: bits 5, 6 and 7 of port C *)
let modifiers = [| "shift"; "ctrl"; "ruslat" |]

module Keys = struct
  type 'a t = {
    keys : 'a; [@bits 64]  (** bit 8 * line + row: the key is down *)
    modifiers : 'a; [@bits 3]  (** shift, ctrl and ruslat from bit 0: the key is down *)
  }
  [@@deriving hardcaml]
end

module I = struct
  type 'a t = { lines : 'a; [@bits 8]  (** port A *) keyboard : 'a Keys.t } [@@deriving hardcaml]
end

module O = struct
  type 'a t = { rows : 'a; [@bits 8]  (** port B *) sense : 'a [@bits 3]  (** port C, bits 7-5 *) }
  [@@deriving hardcaml]
end

let create (i : t I.t) =
  let line n = repeat ~:(i.lines.:(n)) 8 &: i.keyboard.keys.:[(8 * n) + 7, 8 * n] in
  { O.rows = ~:(reduce ~f:( |: ) (List.init 8 line)); sense = ~:(i.keyboard.modifiers) }

type key = Matrix of int  (** its bit of {!Keys.keys} *) | Modifier of int

let find name =
  let index a = Array.find_index (String.equal name) a in
  match (index (Array.concat (Array.to_list matrix)), index modifiers) with
  | Some k, _ -> Some (Matrix k)
  | None, Some k -> Some (Modifier k)
  | None, None -> None

(* CPU clocks, at 16/9 MHz. The monitor takes a key on the 22nd scan that finds it: on the test top,
   with the screen's DMA taking the bus, up to 85,800 clocks, 48 ms, after the press for D, on scan
   line 4, and 93,600, 53 ms, for esc, on line 0, the last one scanned. It repeats a key still held
   224 scans later. *)

(** How long {!typing} holds a key: 70 ms. *)
let hold = 124_444

(** How long it leaves before the next: 40 ms. *)
let gap = 71_112

(** The statements that type [names] one after another from CPU clock [at], each key taking {!hold}
    and {!gap}. *)
let typing ~at names =
  String.concat ""
    (List.mapi
       (fun k name ->
         let down = at + (k * (hold + gap)) in
         Printf.sprintf {|key %s down @%d
key %s up @%d
|} name down name (down + hold))
       names)

(** The key presses of a stimulus, as a run goes: its [key] statements, [@n] counting CPU clocks from
    the release of RESET. *)
module Script = struct
  type t = { stimulus : Stimulus.t; names : (string * key) list }

  let of_stimulus (s : Stimulus.t) =
    let rec names acc = function
      | [] -> Ok { stimulus = s; names = acc }
      | { Stimulus.signal = Key name; at = Sample _; _ } :: rest -> (
          match find name with
          | Some k -> names (if List.mem_assoc name acc then acc else (name, k) :: acc) rest
          | None -> Error (Printf.sprintf "no key %S" name))
      | { signal = Key name; at = Cycle _; _ } :: _ ->
          Error (Printf.sprintf "key %s: only @<CPU clock> times a key" name)
      | _ :: _ -> Error "a key script holds only key statements"
    in
    if s.io <> [] || s.inta <> [] then Error "a key script holds only key statements"
    else names [] s.events

  let parse text = Result.bind (Stimulus.parse text) of_stimulus

  type run = { script : t; schedule : Stimulus.run }

  let start t = { script = t; schedule = Stimulus.start t.stimulus }

  (** The inputs of the keyboard in CPU clock [n]; [n] does not decrease from call to call. *)
  let held r ~n =
    let keys = Bytes.make 64 '0' and mods = Bytes.make 3 '0' in
    List.iter
      (fun (name, key) ->
        if Stimulus.value r.schedule ~n (Key name) then
          match key with
          | Matrix k -> Bytes.set keys (63 - k) '1'
          | Modifier k -> Bytes.set mods (2 - k) '1')
      r.script.names;
    {
      Keys.keys = Bits.of_string (Bytes.to_string keys);
      modifiers = Bits.of_string (Bytes.to_string mods);
    }
end
