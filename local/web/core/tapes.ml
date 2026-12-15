type t = { name : string; path : string; sha256 : string }

let tape name sha256 = { name; path = "tapes/" ^ name ^ ".RK"; sha256 }

let all =
  [
    tape "TETRIS1" "ee3273b7e83d57245942fb29f566c383f8893b61115115e4dcd0099a40c5f8f6";
    tape "XONIX" "b0686edfbd3b2c50245da0e371d80551331c7ee0acbfe72acaa1481713a5cb27";
  ]

let find name = List.find_opt (fun t -> t.name = name) all

let read t bytes =
  if Rk86_session.Session.digest bytes <> t.sha256 then Error (t.name ^ ": not the recorded file")
  else Rk86_spec.Tape.parse bytes
