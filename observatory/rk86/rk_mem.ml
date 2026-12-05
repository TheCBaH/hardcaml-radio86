type region = Shadow | Rom | Ram | Device | Open
type transfer = { region : region; write : bool; addr : int; data : int }
type value = int

let ram_size = 0x8000
let rom_size = 0x800

type t = {
  rom : string;
  ram : Bytes.t;
  mutable shadow : bool;
  offered : (int, int Queue.t) Hashtbl.t;
  mutable log : transfer list;  (** newest first *)
  mutable devices : (int * int) list;  (** newest first *)
}

let poke t addr s =
  if addr < 0 || addr + String.length s > ram_size then invalid_arg "Rk_mem.poke: outside the RAM";
  Bytes.blit_string s 0 t.ram addr (String.length s)

let create ~rom ?(ram = "") () =
  if String.length rom <> rom_size then invalid_arg "Rk_mem.create: size of the ROM";
  let t =
    {
      rom;
      ram = Bytes.make ram_size '\000';
      shadow = true;
      offered = Hashtbl.create 8;
      log = [];
      devices = [];
    }
  in
  poke t 0 ram;
  t

let reset t = t.shadow <- true

let region t ~write addr =
  if write then if addr < ram_size then Ram else Device
  else if t.shadow && addr < 0x1000 then Shadow
  else if addr < ram_size then Ram
  else if addr < 0xe000 then Device
  else if addr < 0xf000 then Open
  else Rom

let ram_byte t addr = Char.code (Bytes.get t.ram addr)
let rom_byte t addr = Char.code t.rom.[addr land (rom_size - 1)]

let offer t ~addr data =
  let q =
    match Hashtbl.find_opt t.offered addr with
    | Some q -> q
    | None ->
        let q = Queue.create () in
        Hashtbl.add t.offered addr q;
        q
  in
  Queue.add data q

(* a read of anything but a device; one of the ROM at its own address releases the shadow *)
let read t addr = function
  | Shadow -> Some (rom_byte t addr)
  | Rom ->
      t.shadow <- false;
      Some (rom_byte t addr)
  | Ram -> Some (ram_byte t addr)
  | Open -> Some 0xff
  | Device -> None

let load8 t addr =
  let addr = addr land 0xffff in
  let region = region t ~write:false addr in
  let data =
    match read t addr region with
    | Some d -> d
    | None -> (
        match Option.bind (Hashtbl.find_opt t.offered addr) Queue.take_opt with
        | Some d -> d
        | None -> 0xff)
  in
  t.log <- { region; write = false; addr; data } :: t.log;
  data

let master_read t addr = read t addr (region t ~write:false addr)
let master_write t addr data = if addr < ram_size then Bytes.set t.ram addr (Char.chr data)

let store8 t addr data =
  let addr = addr land 0xffff and data = data land 0xff in
  let region = region t ~write:true addr in
  master_write t addr data;
  if region = Device then t.devices <- (addr, data) :: t.devices;
  t.log <- { region; write = true; addr; data } :: t.log;
  t

let take t =
  let l = List.rev t.log in
  t.log <- [];
  Hashtbl.reset t.offered;
  l

let device_writes t = List.rev t.devices
