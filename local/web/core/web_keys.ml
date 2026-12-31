module Inject = Rk86_console_core.Inject
module Keymap = Rk86_console_core.Keymap

(* each held code and its key, oldest first *)
type t = (string * Inject.key) list

let empty = []

let map ~code ~key ~ctrl =
  Option.map
    (fun name ->
      let physical = Inject.key name in
      let monitor =
        if name = "shift" || name = "ctrl" then None
        else if name = "ruslat" || List.mem_assoc name Keymap.control then Some physical
        else if String.length key <> 1 then None
        else if ctrl then Keymap.ctrl_of_char (Char.code key.[0])
        else Keymap.key_of_char (Char.code key.[0])
      in
      (physical, monitor))
    (Rk86_spec.Host_keys.find code)

let holds t k = List.exists (fun (_, k') -> k' = k) t

let down t ~code ~physical ~monitor =
  if List.mem_assoc code t then (t, [ Inject.Repeat physical ])
  else
    ( t @ [ (code, physical) ],
      if holds t physical then [] else [ Inject.Down { physical; monitor } ] )

let up t ~code =
  match List.assoc_opt code t with
  | None -> (t, [])
  | Some k ->
      let t = List.remove_assoc code t in
      (t, if holds t k then [] else [ Inject.Up k ])

let holders t =
  List.fold_left
    (fun held (code, k) ->
      if List.mem_assoc k held then
        List.map (fun (k', codes) -> (k', if k' = k then codes @ [ code ] else codes)) held
      else held @ [ (k, [ code ]) ])
    [] t

let blur t = ([], List.map (fun (k, _) -> Inject.Up k) (holders t))
