(* Shared by the tests on synthetic events: the events, and a boundary that prints what it gives. *)
module Events = Rk86_observe.Events
module Session = Rk86_engine.Session
module Clock = Rk86_clock
open Rk86_console_lib

let getc = 0xfe63
let taken = 0xfe6a
let ruslat_at = 0xfe51
let f4_at = 0xf9aa
let putc = 0xfcba
let fetch cycle addr = Events.Fetch { cycle = Clock.of_int cycle; addr }
let reset cycle = Events.Bus (Rk86_observe.Commits.Reset { cycle = Clock.of_int cycle; epoch = 1 })
let release cycle = Events.Reset_release { cycle = Clock.of_int cycle }

let read ?(port = 1) cycle ~pa ~data =
  Events.Ppi
    {
      cycle = Clock.of_int cycle;
      write = false;
      port = Some port;
      data = Some data;
      pa = Some pa;
      pb = None;
      pc = None;
    }

(* a scan: all lines selected, the row of the key high *)
let scan cycle = read cycle ~pa:0 ~data:0xff

(* a read of the line of [key] showing its row low *)
let down cycle k =
  match k.Inject.key with
  | Rk86.Keyboard.Matrix n ->
      read cycle ~pa:(0xff lxor (1 lsl (n / 8))) ~data:(0xff lxor (1 lsl (n mod 8)))
  | Modifier _ -> invalid_arg "Unit.down"

let key = Inject.key
let next_deadline inj = Option.map Clock.to_int (Inject.next_deadline inj)
let tap name = Inject.Tap (key name)

let names (keys, mods) =
  let down =
    List.concat
      (List.init 8 (fun l ->
           List.filter_map
             (fun r ->
               if Int64.logand keys (Int64.shift_left 1L ((8 * l) + r)) <> 0L then
                 Some Rk86.Keyboard.matrix.(l).(r)
               else None)
             (List.init 8 Fun.id)))
  in
  let mods =
    List.filter_map
      (fun m -> if mods land (1 lsl m) <> 0 then Some Rk86.Keyboard.modifiers.(m) else None)
      [ 0; 1; 2 ]
  in
  match down @ mods with [] -> "none" | l -> String.concat "+" l

let show_action = function
  | Session.Keys { keys; modifiers } -> "keys " ^ names (keys, modifiers)
  | Reset -> "reset"
  | Load { entry; _ } -> Printf.sprintf "load %x" entry
  | Stop -> "stop"
  | Checkpoint n -> "checkpoint " ^ n

let show_out ~now (o : Inject.out) =
  List.iter (fun a -> Printf.printf "@%d %s\n" now (show_action a)) o.actions;
  List.iter (fun n -> print_endline (Inject.note_to_string n)) o.notes

(* a session: the injector under test, stepped by boundaries *)
type s = { mutable inj : Inject.t; mutable now : int }

let start ?config () = { inj = Inject.create ?config (); now = 0 }

let at s ?final ?(events = []) ?(requests = []) now =
  let inj, out = Inject.step s.inj ~now:(Clock.of_int now) ?final ~events ~requests in
  s.inj <- inj;
  s.now <- now;
  show_out ~now out

let state s =
  Printf.printf "  [%s, %d queued, sent %s, deadline %s]\n" (Inject.phase s.inj)
    (Inject.queued s.inj)
    (names (Inject.sent s.inj))
    (match Inject.next_deadline s.inj with Some d -> Clock.to_string d | None -> "-")

(* the cold boot up to the first wait for a key at clock [c] *)
let boot ?config ?(c = 1000) () =
  let s = start ?config () in
  at s ~events:[ reset 0; release 4 ] 5;
  at s ~events:[ fetch c getc ] (c + 1);
  s
