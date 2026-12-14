(* Emu80's placement of the keys that type no character of their own (RkKbdLayout: STR on PageUp, PS
   on PageDown) and of the punctuation, by KeyboardEvent.code; RUS/LAT is on F6 here. *)
let table =
  List.init 26 (fun i ->
      let c = String.make 1 (Char.chr (Char.code 'A' + i)) in
      ("Key" ^ c, c))
  @ List.init 10 (fun i -> ("Digit" ^ string_of_int i, string_of_int i))
  @ [
      ("Equal", ":");
      ("Semicolon", ";");
      ("Comma", ",");
      ("Minus", "-");
      ("Period", ".");
      ("Slash", "/");
      ("Backquote", "@");
      ("BracketLeft", "[");
      ("Backslash", "\\");
      ("BracketRight", "]");
      ("Quote", "^");
      ("Space", "space");
      ("Home", "home");
      ("PageUp", "clear");
      ("Escape", "esc");
      ("F1", "f1");
      ("F2", "f2");
      ("F3", "f3");
      ("F4", "f4");
      ("F5", "f5");
      ("Tab", "tab");
      ("PageDown", "lf");
      ("Enter", "enter");
      ("NumpadEnter", "enter");
      ("Backspace", "bksp");
      ("ArrowLeft", "left");
      ("ArrowUp", "up");
      ("ArrowRight", "right");
      ("ArrowDown", "down");
      ("ShiftLeft", "shift");
      ("ShiftRight", "shift");
      ("ControlLeft", "ctrl");
      ("ControlRight", "ctrl");
      ("F6", "ruslat");
    ]

let find code = List.assoc_opt code table
