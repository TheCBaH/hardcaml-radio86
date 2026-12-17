module Samples = Rk86_observe.Samples
module Events = Rk86_observe.Events
module Session = Rk86_engine.Session
module Decode = Rk86_engine.Decode
module Stop = Rk86_engine.Stop

let key name =
  match Rk86.Keyboard.find name with
  | Some (Matrix k) -> Int64.shift_left 1L k
  | _ -> failwith ("no key " ^ name)

let marker = "LOADED01"
let marker_addr = Rk86_observe.Vram.base + (12 * Rk86_observe.Vram.columns) + 30

(* lxi h, marker_addr; then mvi m, c and inx h for each character; then jmp to itself *)
let program =
  let b = Buffer.create 32 in
  let byte v = Buffer.add_char b (Char.chr v) in
  byte 0x21;
  byte (marker_addr land 0xff);
  byte (marker_addr lsr 8);
  String.iter
    (fun c ->
      byte 0x36;
      byte (Char.code c);
      byte 0x23)
    marker;
  let here = Buffer.length b in
  byte 0xc3;
  byte (here land 0xff);
  byte (here lsr 8);
  Buffer.contents b

let program_sha = Session.digest program
let known = Hashtbl.create 8

let register image =
  Hashtbl.replace known (Session.digest image) image;
  image

let program = register program

(* a tape of the program at 0000 with its trailer, and the image it makes *)
let tape =
  let be16 n = String.init 2 (fun i -> Char.chr ((n lsr (8 * (1 - i))) land 0xff)) in
  be16 0
  ^ be16 (String.length program - 1)
  ^ program ^ "\x00\xe6"
  ^ be16 (Rk86.Tape.checksum program)

let tape_image =
  match Rk86.Tape.parse tape with
  | Ok t -> register (Rk86.Tape.image t)
  | Error e -> failwith ("Fixture.tape: " ^ e)

let all_images () = List.of_seq (Hashtbl.to_seq_values known)

let images ~sha256 =
  match Hashtbl.find_opt known sha256 with
  | Some image -> image
  | None -> invalid_arg ("no image " ^ sha256)

let header_of ~initial policy =
  { Session.image = Session.digest initial; rom = Session.rom_identity; policy }

let fold_decode d =
  let events = ref [] and records = ref [] in
  let add (o : Decode.out) =
    events := List.rev_append o.events !events;
    records := List.rev_append o.records !records
  in
  ( (fun b ->
      match Decode.batch d b with
      | Ok o ->
          add o;
          o.events
      | Error m -> failwith ("decode: " ^ m)),
    fun () ->
      add (Decode.close d);
      { Decode.events = List.rev !events; records = List.rev !records } )

type fetch = { first : Rk86_clock.t; accepted : Rk86_clock.t; addr : int }

let fetches events =
  List.filter_map
    (function
      | Events.Cpu
          { first = Some first; cycle; ev = Bus (Done { kind = Fetch; addr = Some addr; _ }) } ->
          Some { first; accepted = cycle; addr }
      | _ -> None)
    events

type recorded = {
  session : Session.t;
  batches : string list;
  decoded : Decode.out;
  before : string;
  after : string;
  ready : int;
}

let record (module E : Rk86_engine.Engine.S) ~tier ~load_at =
  let e = E.create ~tier ~images ~image:"" () in
  let feed, finish = fold_decode (Decode.create ~resolve:images (E.header e)) in
  let lines = ref [] and batches = ref [] in
  let act a =
    lines := { Session.cycle = E.cycle e; action = a } :: !lines;
    E.apply e a
  in
  let run ?stop limit =
    let b = E.run e ~clocks:(limit - Rk86_clock.to_int (E.cycle e)) ?stop () in
    batches := b :: !batches;
    feed b
  in
  let screen () =
    match E.ram e with
    | Some ram -> String.init (String.length marker) (fun k -> Char.chr (ram (marker_addr + k)))
    | None -> ""
  in
  ignore (run load_at);
  act (Load { sha256 = program_sha; entry = 0 });
  let typing = ref [ key "G"; key "enter" ] and down = ref false in
  let ready = ref None and before = ref "" and ended = ref None in
  let stop = Stop.of_list [ Watched_fetch ] in
  let cycle () = Rk86_clock.to_int (E.cycle e) in
  while !ended = None || cycle () < Option.get !ended do
    List.iter
      (function
        | Events.Fetch { addr = 0xfe63; cycle } when (not !down) && !typing <> [] ->
            if !ready = None then begin
              ready := Some (Rk86_clock.to_int cycle);
              before := screen ()
            end;
            act (Keys { keys = List.hd !typing; modifiers = 0 });
            down := true
        | Fetch { addr = 0xfe6a; _ } when !down ->
            act (Keys { keys = 0L; modifiers = 0 });
            typing := List.tl !typing;
            down := false;
            if !typing = [] then ended := Some (cycle () + 200_000)
        | _ -> ())
      (run ~stop (Option.value !ended ~default:20_000_000))
  done;
  let after = screen () and stop = E.cycle e in
  E.close e;
  {
    session =
      {
        Session.header = header_of ~initial:"" "monitor";
        lines = List.rev ({ Session.cycle = stop; action = Stop } :: !lines);
      };
    batches = List.rev !batches;
    decoded = finish ();
    before = !before;
    after;
    ready = Option.get !ready;
  }
