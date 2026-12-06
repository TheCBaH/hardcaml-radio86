(* The CRTC on channel 2 of the DMA controller and the video circuit behind it, wired as in the RK86 and clocked from one master
   clock, without a CPU: the bench writes the registers, answers HRQ with HLDA at once unless it holds
   the bus, and serves the memory reads from [ram]. *)
open Hardcaml
open Signal
module Crtc = Rk86.Crtc
module Video = Rk86.Video
module Dma = Rk86.Dma
module Top = Rk86.Top_min

module I = struct
  type 'a t = {
    clock : 'a;
    rst_in : 'a;
    crtc_read : 'a;
    crtc_write : 'a;
    a0 : 'a;
    dma_write : 'a;
    a : 'a; [@bits 4]
    wdata : 'a; [@bits 8]
    hlda : 'a;
    data : 'a; [@bits 8]
  }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t = {
    crtc : 'a Crtc.O.t;
    character : 'a;  (** the character clock *)
    hrq : 'a;
    addr : 'a; [@bits 16]
    xfer : 'a;  (** a byte for the CRTC *)
    video : 'a Video.O.t; [@rtlprefix "video_"]
  }
  [@@deriving hardcaml]
end

let create (i : _ I.t) =
  let clock = i.clock and rst_in = i.rst_in in
  let tick = Top.enable ~clock ~rst_in Top.cpu_divide in
  let character = Top.enable ~clock ~rst_in Top.crtc_divide in
  let dma = Dma.O.Of_signal.wires () in
  let xfer = dma.xfer &: dma.dack.:(2) &: dma.memw in
  let crtc =
    Crtc.create
      {
        Crtc.I.clock;
        rst_in;
        tick = character;
        read = i.crtc_read;
        write = i.crtc_write;
        a0 = i.a0;
        wdata = i.wdata;
        dack = dma.dack.:(2);
        xfer;
        data = i.data;
      }
  in
  Dma.O.Of_signal.assign dma
    (Dma.create
       {
         Dma.I.clock;
         rst_in;
         tick;
         write = i.dma_write;
         a = i.a;
         wdata = i.wdata;
         drq = concat_msb [ gnd; crtc.drq; zero 2 ];
         hlda = i.hlda;
         ready = vdd;
       });
  let video =
    Video.create
      {
        Video.I.clock;
        rst_in;
        tick = character;
        scan = crtc.scan;
        lc = crtc.lc;
        hrtc = crtc.hrtc;
        vrtc = crtc.vrtc;
      }
  in
  { O.crtc; character; hrq = dma.hrq; addr = dma.addr; xfer; video }

module Sim = Cyclesim.With_interface (I) (O)

let get r = Bits.to_int !r
let set r v = r := Bits.of_int ~width:(Bits.width !r) v

type t = {
  sim : (Bits.t ref I.t, Bits.t ref O.t) Cyclesim.t;
  i : Bits.t ref I.t;
  o : Bits.t ref O.t;  (** as the cycle just run showed them, before its edge *)
  next : Bits.t ref O.t;  (** after it *)
  ram : Bytes.t;
  mutable held : bool;  (** the bus is not granted *)
  mutable cycles : int;
}

let screen = 0x76d0
let columns = 78
let rows = 30

let start () =
  let sim = Sim.create create in
  let i = Cyclesim.inputs sim in
  {
    sim;
    i;
    o = Cyclesim.outputs ~clock_edge:Before sim;
    next = Cyclesim.outputs sim;
    ram = Bytes.make 0x8000 '\000';
    held = false;
    cycles = 0;
  }

let cycle ?(each = ignore) t =
  set t.i.data (Char.code (Bytes.get t.ram (get t.next.addr land 0x7fff)));
  set t.i.hlda (if t.held then 0 else get t.next.hrq);
  Cyclesim.cycle t.sim;
  t.cycles <- t.cycles + 1;
  each t

let until ?(budget = 2_000_000) ?each t stop =
  let rec go n =
    if n = 0 then failwith "Crtc_rig.until: budget";
    cycle ?each t;
    if not (stop t) then go (n - 1)
  in
  go budget

let clocks ?each t n =
  for _ = 1 to n do
    cycle ?each t
  done

(* a write of the CRTC that commits on one clock; whether it was flagged *)
let crtc_write t a0 byte =
  set t.i.a0 a0;
  set t.i.wdata byte;
  set t.i.crtc_write 1;
  cycle t;
  set t.i.crtc_write 0;
  get t.o.crtc.unsupported = 1

let command t byte = ignore (crtc_write t 1 byte : bool)
let parameter t byte = ignore (crtc_write t 0 byte : bool)

(* a read that commits on one clock, and the byte it accepts *)
let crtc_read t a0 =
  set t.i.a0 a0;
  set t.i.crtc_read 1;
  cycle t;
  set t.i.crtc_read 0;
  get t.o.crtc.rdata

let status t = crtc_read t 1

let dma_write t a byte =
  set t.i.a a;
  set t.i.wdata byte;
  set t.i.dma_write 1;
  cycle t;
  set t.i.dma_write 0

let monitor_parameters = [ 0x4d; 0x1d; 0x99; 0x93 ]

(* the first half of the monitor's entry_video: Reset, its parameters and Start Display *)
let init_crtc ?(parameters = monitor_parameters) t =
  command t 0x00;
  List.iter (parameter t) parameters;
  command t 0x27

let channel_two t =
  List.iter (fun (a, v) -> dma_write t a v) [ (4, 0xd0); (4, 0x76); (5, 0x23); (5, 0x49) ]

let init_dma t =
  dma_write t 8 0x80;
  channel_two t;
  dma_write t 8 0xa4

(* a poll of the status every 100 clocks until IR *)
let wait_ir t =
  let rec go n =
    if n = 0 then failwith "Crtc_rig.wait_ir";
    clocks t 100;
    if status t land (1 lsl Crtc.ir_bit) = 0 then go (n - 1)
  in
  go 10_000

(* the monitor's entry_video *)
let entry_video ?parameters t =
  init_crtc ?parameters t;
  wait_ir t;
  init_dma t

(* the raster of the cycle just run *)
let at t =
  let s = t.o.crtc.scan in
  (get s.field, get s.row, get s.line, get s.column)

let scan_line t =
  let _, row, line, _ = at t in
  (row * 10) + line

(* runs until a field ends: the next cycle is the first of the field that follows *)
let next_field ?each t = until ?each t (fun t -> get t.o.crtc.frame = 1)

type cell = {
  char : int;
  attr : int;
  vsp : bool;
  lten : bool;
  rvv : bool;
  hlgt : bool;
  cursor : bool;
}

(* the displayed positions of the field that follows, by row, line and column *)
let field ?(each = ignore) t =
  let blank =
    { char = 0; attr = 0; vsp = true; lten = false; rvv = false; hlgt = false; cursor = false }
  in
  let cells = Array.init rows (fun _ -> Array.init 10 (fun _ -> Array.make columns blank)) in
  let seen = ref 0 in
  next_field
    ~each:(fun t ->
      each t;
      let s = t.o.crtc.scan in
      if get s.strobe = 1 then begin
        incr seen;
        let flag r = get r = 1 in
        cells.(get s.row).(get s.line).(get s.column) <-
          {
            char = get s.char;
            attr = get s.attr;
            vsp = flag s.vsp;
            lten = flag s.lten;
            rvv = flag s.rvv;
            hlgt = flag s.hlgt;
            cursor = flag s.cursor;
          }
      end)
    t;
  if !seen <> rows * 10 * columns then failwith "Crtc_rig.field: positions";
  cells

(* the characters of a row as its second line shows them: a blank position is a space *)
let text cells row =
  String.init columns (fun column ->
      let c = cells.(row).(1).(column) in
      if c.vsp then ' ' else if c.char >= 0x20 && c.char < 0x60 then Char.chr c.char else '?')

(* a screen of printable ASCII, each row its number and a run that starts later than the row above *)
let synthetic row column =
  let label = Printf.sprintf "ROW %02d: " row in
  if column < String.length label then label.[column]
  else Char.chr (0x21 + ((row + column) mod 0x3f))

let load t f =
  for row = 0 to rows - 1 do
    for column = 0 to columns - 1 do
      Bytes.set t.ram (screen + (row * columns) + column) (f row column)
    done
  done

(* whether every row of [cells] shows [f] *)
let shows cells f =
  List.for_all (fun row -> text cells row = String.init columns (f row)) (List.init rows Fun.id)

(* a machine that has programmed the screen as the monitor does, run to the end of the field in
   which the DMA starts *)
let displaying ?parameters ?(fill = synthetic) () =
  let t = start () in
  load t fill;
  entry_video ?parameters t;
  next_field t;
  t
