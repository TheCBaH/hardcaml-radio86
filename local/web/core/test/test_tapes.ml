module Tapes = Rk86_web_core.Tapes

let root = "../../../../"
let read path = In_channel.with_open_bin (root ^ path) In_channel.input_all
let games = "thirdparty/emu80v4/dist/rk86/sdcard/GAMES/"

let contains line part =
  let n = String.length part in
  let rec at i = i + n <= String.length line && (String.sub line i n = part || at (i + 1)) in
  at 0

let%expect_test "the hosted tapes are those of PROVENANCE.md, and the page's menu" =
  let provenance = String.split_on_char '\n' (read "PROVENANCE.md") in
  let page = read "local/web/app/index.html" in
  List.iter
    (fun (t : Tapes.t) ->
      let recorded =
        List.exists
          (fun l -> contains l ("`GAMES/" ^ t.name ^ ".RK`") && contains l t.sha256)
          provenance
      in
      let menu = contains page ("<option>" ^ t.name ^ "</option>") in
      match Tapes.read t (read (games ^ t.name ^ ".RK")) with
      | Ok tape ->
          Printf.printf "%s %s %04X-%04X recorded %b menu %b\n" t.name t.path tape.start tape.end_
            recorded menu
      | Error m -> print_endline m)
    Tapes.all;
  (match Tapes.read (List.hd Tapes.all) "\xe6" with
  | Error m -> print_endline m
  | Ok _ -> print_endline "taken");
  Printf.printf "%b\n" (Tapes.find "NONE" = None);
  [%expect
    {|
    TETRIS1 tapes/TETRIS1.RK 0000-04FF recorded true menu true
    XONIX tapes/XONIX.RK 0000-07C2 recorded true menu true
    TETRIS1: not the recorded file
    true
    |}]
