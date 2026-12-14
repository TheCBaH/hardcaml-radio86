module Clock = Rk86_clock
module Instr = I8080_core.Instr
module Regs = I8080_core.Regs

type phase =
  | Boot
  | Prompt
  | Line_input
  | Parse
  | Command of char
  | User of int
  | Breakpoint_return of int option

let phase_name = function
  | Boot -> "boot"
  | Prompt -> "prompt"
  | Line_input -> "line input"
  | Parse -> "parse"
  | Command c -> Printf.sprintf "command %c" c
  | User a -> Printf.sprintf "user program %04x" a
  | Breakpoint_return None -> "breakpoint return"
  | Breakpoint_return (Some a) -> Printf.sprintf "breakpoint return from %04x" a

type line_end = Enter | Dot

type out =
  | Phase of { cycle : Clock.t; phase : phase }
  | Routine of {
      name : string;
      addr : int;
      first : Clock.t;
      last : Clock.t;
      depth : int;
      returned : bool;
    }
  | Line of { cycle : Clock.t; text : string; ended : line_end }
  | Command_line of {
      cycle : Clock.t;
      letter : char;
      parameters : (int option * int option * int option) option;
      second : bool option;
    }
  | Refused of { cycle : Clock.t }
  | Planted of { cycle : Clock.t; addr : int; saved : int option }
  | Restored of { cycle : Clock.t; addr : int; value : int option; original : bool }
  | Cursor of { cycle : Clock.t; addr : int option; x : int option; y : int option }
  | Ruslat of { cycle : Clock.t; rus : bool option }

(* the symbols the phases hang on *)
let symbol name =
  match Labels.address name with Some a -> a | None -> failwith ("Rk86 monitor: no " ^ name)

let entry_start = symbol "ENTRY_START"
let prompt_loop = symbol "PROMPT_LOOP"
let input_string = symbol "INPUT_STRING"
let input_string_end = symbol "INPUT_STRING_END"
let back_kbd_buf = symbol "BACK_KBD_BUF"
let print_error = symbol "PRINT_ERROR"
let return_address = symbol "RETURN_ADDRESS"
let jump_to_go = symbol "JUMP_TO_GO"
let cursor_addr = symbol "CURSOR_ADDR"
let cursor_xy = symbol "CURSOR_XY"
let ruslat_flag = symbol "RUSLAT_FLAG"
let parameters = List.map symbol [ "CMD_PARAMETER_1"; "CMD_PARAMETER_2"; "CMD_PARAMETER_3" ]
let second_present = symbol "PARAM_2_PRESENT"
let stop_value = symbol "STOP_ADDR_VALUE"
let buffer = symbol "KBD_BUF"
let buffer_length = 32
let rst6 = 0x30

(* where the command processor jumps to *)
let commands =
  List.map symbol
    [
      "CMD_D";
      "CMD_C";
      "CMD_F";
      "CMD_S";
      "CMD_T";
      "CMD_M";
      "CMD_G";
      "CMD_I";
      "CMD_O";
      "CMD_L";
      "CMD_R";
      "PRINT_REGS";
      "EXT_F000";
    ]

let names =
  lazy
    (let t = Hashtbl.create 256 in
     List.iter
       (fun (name, a) -> if a >= 0xf000 && not (Hashtbl.mem t a) then Hashtbl.add t a name)
       Labels.all;
     t)

let name_of a =
  match Hashtbl.find_opt (Lazy.force names) a with Some n -> n | None -> Printf.sprintf "%04x" a

type frame = { addr : int; sp : int; since : Clock.t }

type t = {
  memory : Commits.Mem_fold.t;
  phase : phase option;
  resume : phase option;  (** where the line being read returns to *)
  frames : frame list;  (** the innermost first *)
  called : int option;  (** SP after a call: the next instruction is the routine's first *)
  previous : (int option * int list) option;  (** PC and bytes of the instruction before *)
  planted : (int * int option) option;
  cursor : int option * int option * int option;  (** as last reported *)
  ruslat : int option;
  moved : Clock.t option;  (** the cycle of the last write to the cursor not yet reported *)
  flagged : Clock.t option;  (** and to the RUS/LAT flag *)
  last : Clock.t;
}

let init ?ram () =
  let memory = Commits.Mem_fold.create ~size:0x8000 ?baseline:ram () in
  {
    memory;
    phase = None;
    resume = None;
    frames = [];
    called = None;
    previous = None;
    planted = None;
    cursor = (None, None, None);
    ruslat = None;
    moved = None;
    flagged = None;
    last = Clock.zero;
  }

let byte t a = Commits.Mem_fold.byte t.memory a

let word t a =
  match (byte t a, byte t (a + 1)) with Some l, Some h -> Some ((h lsl 8) lor l) | _ -> None

let text t ~ended =
  let b = Buffer.create buffer_length in
  let rec go k =
    if k < buffer_length then
      match byte t (buffer + k) with
      | Some 0x0d -> ()
      | Some c ->
          if c >= 0x20 && c < 0x7f then Buffer.add_char b (Char.chr c)
          else Printf.bprintf b "\\x%02x" c;
          if not (ended = Dot && c = Char.code '.') then go (k + 1)
      | None -> Buffer.add_string b "\\x??"
  in
  go 0;
  Buffer.contents b

(* a write of the CPU *)
let write t ~cycle a data =
  let t =
    if a >= cursor_addr && a < cursor_xy + 2 then { t with moved = Some cycle }
    else if a = ruslat_flag then { t with flagged = Some cycle }
    else t
  in
  match (t.phase, t.planted) with
  | Some (Command 'G'), _
    when data = Some 0xf7
         && word t (List.nth parameters 1) = Some a
         && word t (List.hd parameters) <> Some a ->
      let saved = byte t stop_value in
      ({ t with planted = Some (a, saved) }, [ Planted { cycle; addr = a; saved } ])
  | Some (Breakpoint_return _), Some (at, saved) when at = a ->
      let original = data <> None && data = saved in
      ({ t with planted = None }, [ Restored { cycle; addr = a; value = data; original } ])
  | _ -> (t, [])

let enter t ~cycle phase = ({ t with phase = Some phase }, [ Phase { cycle; phase } ])
let line t ~cycle ended = Line { cycle; text = text t ~ended; ended }

let command t ~cycle =
  let letter =
    match byte t buffer with Some c when c >= 0x20 && c < 0x7f -> Char.chr c | _ -> '?'
  in
  let takes_none = letter = 'X' || letter = 'U' in
  let parameters, second =
    if takes_none then (None, None)
    else
      match List.map (word t) parameters with
      | [ a; b; c ] -> (Some (a, b, c), Option.map (( = ) 0xff) (byte t second_present))
      | _ -> (None, None)
  in
  let t, phase = enter t ~cycle (Command letter) in
  (t, phase @ [ Command_line { cycle; letter; parameters; second } ])

(* [previous] is a [jz] or [jmp] to [pc] in the command processor, between the prompt and the line
   editor: [CMD_F] is also a loop and a routine *)
let dispatched previous pc =
  match previous with
  | Some (Some at, [ (0xca | 0xc3); lo; hi ]) ->
      at >= prompt_loop && at < back_kbd_buf && (hi lsl 8) lor lo = pc
  | _ -> false

(* the phase the fetch of the instruction at [pc] begins *)
let anchor t ~cycle pc =
  let user = match t.phase with Some (User _) -> true | _ -> false in
  if pc = entry_start then enter t ~cycle Boot
  else if pc = prompt_loop then
    let ended = if t.phase = Some Line_input then [ line t ~cycle Dot ] else [] in
    let t, phase = enter t ~cycle Prompt in
    (t, ended @ phase)
  else if user then
    let previous = t.previous in
    if pc = rst6 then
      match previous with
      | Some (at, [ 0xf7 ]) -> enter t ~cycle (Breakpoint_return at)
      | _ -> (t, [])
    else if pc = return_address then enter t ~cycle (Breakpoint_return None)
    else (t, [])
  else if t.phase = Some (Command 'G') && Option.map fst t.previous = Some (Some jump_to_go) then
    enter t ~cycle (User pc)
  else if pc = input_string then enter { t with resume = t.phase } ~cycle Line_input
  else if pc = input_string_end && t.phase = Some Line_input then
    let ended = line t ~cycle Enter in
    match if t.resume = Some Prompt then Some Parse else t.resume with
    | Some p ->
        let t, phase = enter t ~cycle p in
        (t, ended :: phase)
    | None -> ({ t with phase = None }, [ ended ])
  else if t.phase = Some Parse && List.mem pc commands && dispatched t.previous pc then
    command t ~cycle
  else if pc = print_error then (t, [ Refused { cycle } ])
  else (t, [])

(* a call, taken or not, or a restart *)
let calls op = op = 0xcd || op land 0xc7 = 0xc4 || op land 0xc7 = 0xc7

let routine ~returned ~last ~depth (f : frame) =
  Routine { name = name_of f.addr; addr = f.addr; first = f.since; last; depth; returned }

(* the routines that SP [sp] is above *)
let rec leave frames ~sp ~last found =
  match frames with
  | f :: rest when f.sp < sp ->
      leave rest ~sp ~last (routine ~returned:true ~last ~depth:(List.length rest) f :: found)
  | _ -> (frames, List.rev found)

let cut t =
  let rec go found = function
    | [] -> List.rev found
    | f :: rest ->
        go (routine ~returned:false ~last:t.last ~depth:(List.length rest) f :: found) rest
  in
  ({ t with frames = []; called = None }, go [] t.frames)

let reported t =
  let t, cursor =
    match t.moved with
    | None -> (t, [])
    | Some cycle ->
        let now = (word t cursor_addr, byte t cursor_xy, byte t (cursor_xy + 1)) in
        let addr, x, y = now in
        ( { t with moved = None; cursor = now },
          if now = t.cursor then [] else [ Cursor { cycle; addr; x; y } ] )
  in
  match t.flagged with
  | None -> (t, cursor)
  | Some cycle ->
      let now = byte t ruslat_flag in
      ( { t with flagged = None; ruslat = now },
        cursor
        @ if now = t.ruslat then [] else [ Ruslat { cycle; rus = Option.map (( <> ) 0) now } ] )

let instruction t ~first ~cycle (i : Instr.t) =
  let t =
    match (t.called, i.pc) with
    | Some sp, Some addr -> { t with frames = { addr; sp; since = first } :: t.frames }
    | _ -> t
  in
  let t, phases = match i.pc with Some pc -> anchor t ~cycle:first pc | None -> (t, []) in
  let sp get = Option.bind get (fun (r : Regs.t) -> r.sp) in
  let before = sp i.before and after = sp i.after in
  let frames, left =
    match after with Some sp -> leave t.frames ~sp ~last:cycle [] | None -> (t.frames, [])
  in
  let called =
    match (i.bytes, before, after) with
    | op :: _, Some b, Some a when calls op && a = (b - 2) land 0xffff -> Some a
    | _ -> None
  in
  let t = { t with frames; called; previous = Some (i.pc, i.bytes) } in
  let t, vars = reported t in
  (t, phases @ left @ vars)

let step t (e : Events.t) =
  match e with
  | Bus o -> (
      let t = { t with memory = Commits.Mem_fold.step t.memory o } in
      match o with
      | Commit { write = Some true; owner = Some Cpu; addr = Some a; data; cycle; _ } ->
          write t ~cycle a data
      | _ -> (t, []))
  | Cpu { first; cycle; ev = I8080_core.Events.Instr (Instruction i) } when i.complete ->
      instruction { t with last = cycle } ~first:(Option.value first ~default:cycle) ~cycle i
  | Cpu { ev = I8080_core.Events.Bus (I8080_core.Bus.Reset _); _ } ->
      let t, cut = cut t in
      ({ t with phase = None; resume = None; previous = None; planted = None }, cut)
  | _ -> (t, [])

let finish t = cut t
