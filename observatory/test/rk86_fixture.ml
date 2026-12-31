open Hardcaml
open Signal

type commit = { write : bool; addr : int; data : int; dma : bool }
type ppi = { read : bool; write : bool; pa : int; pb : int; pc : int }
type dma = { hrq : bool; dack : int; tc : bool }

type crtc = {
  drq : bool;
  scan : bool;
  field : int;
  row : int;
  line : int;
  column : int;
  char : int;
  attr : int;
  video : int;
  fill_buf : bool;
  fill_field : int;
  fill_row : int;
  frame : bool;
  underrun : bool;
}

type row = {
  tick : bool;
  reset : bool;
  a : int;
  dout : int;
  dout_en : bool;
  di : int;
  sync : bool;
  dbin : bool;
  wr_n : bool;
  wait : bool;
  hlda : bool;
  pc : int;
  commit : commit option;
  ppi : ppi;
  dma : dma;
  crtc : crtc;
  unsupported : int;
}

let period = 4

let idle =
  {
    tick = false;
    reset = false;
    a = 0;
    dout = 0;
    dout_en = false;
    di = 0;
    sync = false;
    dbin = false;
    wr_n = true;
    wait = false;
    hlda = false;
    pc = 0;
    commit = None;
    ppi = { read = false; write = false; pa = 0xff; pb = 0xff; pc = 0xff };
    dma = { hrq = false; dack = 0; tc = false };
    crtc =
      {
        drq = false;
        scan = false;
        field = 0;
        row = 0;
        line = 0;
        column = 0;
        char = 0;
        attr = 0;
        video = 0;
        fill_buf = false;
        fill_field = 0;
        fill_row = 0;
        frame = false;
        underrun = false;
      };
    unsupported = 0;
  }

let tstate row = List.init period (fun k -> { row with tick = k = period - 1 })
let at k f rows = List.mapi (fun i r -> if i = k then f r else r) rows
let committing c rows = at (period - 1) (fun r -> { r with commit = Some c }) rows
let reset = tstate { idle with reset = true }
let t1 ~pc ~status a = tstate { idle with pc; a; dout = status; dout_en = true; sync = true }

(* MOV M,A and the like: M1 of four T-states *)
let fetch ~pc op =
  let after = { idle with pc = pc + 1; a = pc } in
  t1 ~pc ~status:0xa2 pc
  @ committing
      { write = false; addr = pc; data = op; dma = false }
      (tstate { after with dbin = true; di = op })
  (* the byte stays for the T3 sample, where the bus model takes it *)
  @ tstate { after with di = op }
  @ tstate after

let write ~pc ~addr data =
  let driven = { idle with pc; a = addr; dout = data; dout_en = true } in
  t1 ~pc ~status:0x00 addr @ tstate driven
  @ committing { write = true; addr; data; dma = false } (tstate { driven with wr_n = false })

module I = struct
  type 'a t = { clock : 'a } [@@deriving hardcaml]
end

(* the observation outputs of a machine top, with HL fixed at 2000 and A at 2a *)
module O = struct
  type 'a t = {
    obs_tick : 'a;
    obs_reset : 'a;
    obs_row : 'a; [@bits 16]
    a : 'a; [@bits 16]
    dout : 'a; [@bits 8]
    dout_en : 'a;
    obs_cpu_di : 'a; [@bits 8]
    sync : 'a;
    dbin : 'a;
    wr_n : 'a;
    wait_ : 'a;
    hlda : 'a;
    inte : 'a;
    obs_ready : 'a;
    obs_hold : 'a;
    obs_int : 'a;
    acc : 'a; [@bits 8]
    bc : 'a; [@bits 16]
    de : 'a; [@bits 16]
    hl : 'a; [@bits 16]
    sp : 'a; [@bits 16]
    pc : 'a; [@bits 16]
    wz : 'a; [@bits 16]
    z : 'a;
    s : 'a;
    p : 'a;
    c : 'a;
    ac : 'a;
    bus_commit : 'a;
    bus_write : 'a;
    bus_addr : 'a; [@bits 16]
    bus_data : 'a; [@bits 8]
    bus_owner : 'a;
    obs_ppi_read : 'a;
    obs_ppi_write : 'a;
    obs_ppi_pa : 'a; [@bits 8]
    obs_ppi_pb : 'a; [@bits 8]
    obs_ppi_pc : 'a; [@bits 8]
    obs_hrq : 'a;
    obs_dack : 'a; [@bits 4]
    obs_tc : 'a;
    obs_drq : 'a;
    obs_scan_strobe : 'a;
    obs_scan_field : 'a; [@bits 16]
    obs_scan_row : 'a; [@bits 7]
    obs_scan_line : 'a; [@bits 4]
    obs_scan_column : 'a; [@bits 8]
    obs_scan_char : 'a; [@bits 7]
    obs_scan_attr : 'a; [@bits 6]
    obs_scan_vsp : 'a;
    obs_scan_lten : 'a;
    obs_scan_rvv : 'a;
    obs_scan_hlgt : 'a;
    obs_scan_cursor : 'a;
    obs_fill_buf : 'a;
    obs_fill_field : 'a; [@bits 16]
    obs_fill_row : 'a; [@bits 7]
    obs_frame : 'a;
    obs_underrun : 'a;
    unsupported : 'a; [@bits 4]
  }
  [@@deriving hardcaml]
end

let create rows (i : _ I.t) =
  let last = List.length rows - 1 in
  if last < 1 || last > 0xffff then invalid_arg "Rk86_fixture: rows";
  (* the counter stops at the last row; no reset of the table clears it *)
  let n =
    reg_fb (Reg_spec.create ~clock:i.clock ()) ~width:16 ~f:(fun n ->
        mux2 (n ==:. last) n (n +:. 1))
  in
  let sel = n.:[Int.max 1 (num_bits_to_represent last) - 1, 0] in
  let column width f = mux sel (List.map (fun r -> of_int ~width (f r)) rows) in
  let bit f = column 1 (fun r -> Bool.to_int (f r)) in
  let commit f =
    column 1 (fun r -> match r.commit with Some c -> Bool.to_int (f c) | None -> 0)
  in
  let record width f = column width (fun r -> match r.commit with Some c -> f c | None -> 0) in
  let video n = bit (fun r -> r.crtc.video land (1 lsl n) <> 0) in
  let zero16 = zero 16 in
  {
    O.obs_tick = bit (fun r -> r.tick);
    obs_reset = bit (fun r -> r.reset);
    obs_row = n;
    a = column 16 (fun r -> r.a);
    dout = column 8 (fun r -> r.dout);
    dout_en = bit (fun r -> r.dout_en);
    obs_cpu_di = column 8 (fun r -> r.di);
    sync = bit (fun r -> r.sync);
    dbin = bit (fun r -> r.dbin);
    wr_n = bit (fun r -> r.wr_n);
    wait_ = bit (fun r -> r.wait);
    hlda = bit (fun r -> r.hlda);
    inte = gnd;
    obs_ready = vdd;
    obs_hold = bit (fun r -> r.hlda);
    obs_int = gnd;
    acc = of_int ~width:8 0x2a;
    bc = zero16;
    de = zero16;
    hl = of_int ~width:16 0x2000;
    sp = zero16;
    pc = column 16 (fun r -> r.pc);
    wz = zero16;
    z = gnd;
    s = gnd;
    p = gnd;
    c = gnd;
    ac = gnd;
    bus_commit = bit (fun r -> r.commit <> None);
    bus_write = commit (fun c -> c.write);
    bus_addr = record 16 (fun c -> c.addr);
    bus_data = record 8 (fun c -> c.data);
    bus_owner = commit (fun c -> c.dma);
    obs_ppi_read = bit (fun r -> r.ppi.read);
    obs_ppi_write = bit (fun r -> r.ppi.write);
    obs_ppi_pa = column 8 (fun r -> r.ppi.pa);
    obs_ppi_pb = column 8 (fun r -> r.ppi.pb);
    obs_ppi_pc = column 8 (fun r -> r.ppi.pc);
    obs_hrq = bit (fun r -> r.dma.hrq);
    obs_dack = column 4 (fun r -> r.dma.dack);
    obs_tc = bit (fun r -> r.dma.tc);
    obs_drq = bit (fun r -> r.crtc.drq);
    obs_scan_strobe = bit (fun r -> r.crtc.scan);
    obs_scan_field = column 16 (fun r -> r.crtc.field);
    obs_scan_row = column 7 (fun r -> r.crtc.row);
    obs_scan_line = column 4 (fun r -> r.crtc.line);
    obs_scan_column = column 8 (fun r -> r.crtc.column);
    obs_scan_char = column 7 (fun r -> r.crtc.char);
    obs_scan_attr = column 6 (fun r -> r.crtc.attr);
    obs_scan_vsp = video 0;
    obs_scan_lten = video 1;
    obs_scan_rvv = video 2;
    obs_scan_hlgt = video 3;
    obs_scan_cursor = video 4;
    obs_fill_buf = bit (fun r -> r.crtc.fill_buf);
    obs_fill_field = column 16 (fun r -> r.crtc.fill_field);
    obs_fill_row = column 7 (fun r -> r.crtc.fill_row);
    obs_frame = bit (fun r -> r.crtc.frame);
    obs_underrun = bit (fun r -> r.crtc.underrun);
    unsupported = column 4 (fun r -> r.unsupported);
  }

module Sim = Cyclesim.With_interface (I) (O)

let vcd rows =
  let file = Filename.temp_file "rk86" ".vcd" in
  Out_channel.with_open_bin file (fun oc ->
      let sim = Vcd.wrap oc (Sim.create (create rows)) in
      Cyclesim.reset sim;
      List.iter (fun _ -> Cyclesim.cycle sim) rows);
  file
