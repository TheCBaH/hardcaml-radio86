(* The line typed after Ctrl-] l. *)
module P = Rk86_console_lib.Term.Parser
module Prompt = Rk86_console_lib.Prompt

let key ?(mods = 0) ?(text = []) ?shifted code =
  P.Key (P.Press, { P.code; shifted; base = None; mods; text })

let ch c = key ~text:[ Char.code c ] (P.Char (Char.code c))

let show = function
  | Prompt.Editing s -> Printf.sprintf "editing %S" s
  | Done s -> Printf.sprintf "done %S" s
  | Cancelled -> "cancelled"

let run events =
  let rec go t = function
    | [] -> ()
    | ev :: rest -> (
        let r = Prompt.feed t ev in
        print_endline (show r);
        match r with Editing s -> go s rest | Done _ | Cancelled -> ())
  in
  go "" events

let%expect_test "typing" =
  run
    [
      ch 'a';
      P.Text_only [ 0x62; 0x63 ];
      key P.Backspace;
      key ~mods:P.shift ~shifted:(Char.code 'D') (P.Char (Char.code 'd'));
      P.Key (P.Release, { P.code = P.Char 100; shifted = None; base = None; mods = 0; text = [] });
      key P.Enter;
    ];
  [%expect
    {|
    editing "a"
    editing "abc"
    editing "ab"
    editing "abD"
    editing "abD"
    done "abD"
    |}]

let%expect_test "editing_and_cancelling" =
  run [ ch 'x'; key ~mods:P.ctrl (P.Char (Char.code 'u')); ch 'y'; key P.Escape ];
  run [ key P.Enter ];
  run [ P.Text_only [ 0xe9 ]; key P.Backspace; key (P.F 1); key P.Up; ch '/'; key P.Enter ];
  [%expect
    {|
    editing "x"
    editing ""
    editing "y"
    cancelled
    cancelled
    editing "\195\169"
    editing ""
    editing ""
    editing ""
    editing "/"
    done "/"
    |}]
