type mode = On | Off | Auto

let mode_of_string = function
  | "on" -> Some On
  | "off" -> Some Off
  | "auto" -> Some Auto
  | _ -> None

type keys = Legacy | Kitty of int

let negotiate flags =
  let has b = flags land b <> 0 in
  if has 2 && has 8 && (has 4 || has 16) then Kitty flags else Legacy

let probe = "\027[?u\027[c"
let push = "\027[>31u"
let pop = "\027[<u"

type phase =
  | Probing of { deadline : float; flags : int option }
  | Verifying of { deadline : float; flags : int option }
  | Settled of keys

type t = { phase : phase; timeout : float; pushed : bool }

let start mode ~now ?(timeout = 0.2) () =
  match mode with
  | Off -> ({ phase = Settled Legacy; timeout; pushed = false }, "")
  | On -> ({ phase = Settled (Kitty 31); timeout; pushed = true }, push)
  | Auto ->
      ( { phase = Probing { deadline = now +. timeout; flags = None }; timeout; pushed = false },
        probe )

let settle t keys = { t with phase = Settled keys }
let give_up t = ({ t with phase = Settled Legacy; pushed = false }, if t.pushed then pop else "")

let feed t ~now (e : Term_parser.event) =
  match (t.phase, e) with
  | Probing p, Kitty_flags f -> ({ t with phase = Probing { p with flags = Some f } }, "")
  | Probing { flags = Some _; _ }, Attributes _ ->
      ( { t with phase = Verifying { deadline = now +. t.timeout; flags = None }; pushed = true },
        push ^ probe )
  | Probing { flags = None; _ }, Attributes _ -> (settle t Legacy, "")
  | Verifying v, Kitty_flags f -> ({ t with phase = Verifying { v with flags = Some f } }, "")
  | Verifying { flags = Some f; _ }, Attributes _ -> (
      match negotiate f with Kitty _ as k -> (settle t k, "") | Legacy -> give_up t)
  | Verifying { flags = None; _ }, Attributes _ -> give_up t
  | _ -> (t, "")

let tick t ~now =
  match t.phase with
  | Probing { deadline; _ } when now >= deadline -> (settle t Legacy, "")
  | Verifying { deadline; _ } when now >= deadline -> give_up t
  | _ -> (t, "")

let deadline t =
  match t.phase with
  | Probing { deadline; _ } | Verifying { deadline; _ } -> Some deadline
  | Settled _ -> None

let keys t = match t.phase with Settled k -> Some k | _ -> None
let pushed t = t.pushed
let leave t = if t.pushed then pop else ""
