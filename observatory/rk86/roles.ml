(* The roles of the trace profile ["rk86/1"], with their widths: the logical CPU profile of
   [local/manifest.json], the commit record, PPI 1, the DMA controller, whose HLDA is the CPU's, then
   the CRTC. A producer's binding is a [string t] of paths, so a new role does not compile until
   every binding names it. *)

type 'a t = {
  clock : 'a;  (** the master clock *)
  tick : 'a;  (** the CPU tick enable: a T-state is a master sample where it is high *)
  rst_in : 'a;
  a : 'a; [@bits 16]
  dout : 'a; [@bits 8]
  dout_en : 'a;  (** [dout] is driven *)
  di : 'a; [@bits 8]
  sync : 'a;
  dbin : 'a;
  wr_n : 'a;
  wait : 'a;
  hlda : 'a;
  inte : 'a;
  ready : 'a;
  hold : 'a;
  int_req : 'a;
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
  bus_commit : 'a;  (** one master clock: a transfer completed *)
  bus_write : 'a;
  bus_addr : 'a; [@bits 16]
  bus_data : 'a; [@bits 8]  (** the byte accepted by a read, written by a write *)
  bus_owner : 'a;  (** 0: the CPU, 1: the DMA *)
  ppi_read : 'a;  (** one master clock: a CPU read of PPI 1 commits *)
  ppi_write : 'a;  (** one master clock: a CPU write to PPI 1 commits *)
  ppi_pa : 'a; [@bits 8]  (** the pins of PPI 1: the keyboard's scan lines *)
  ppi_pb : 'a; [@bits 8]  (** the keyboard's rows *)
  ppi_pc : 'a; [@bits 8]  (** the keyboard's modifiers and the tape *)
  hrq : 'a;  (** the DMA controller asks for the bus *)
  dack : 'a; [@bits 4]  (** the acknowledged channel *)
  tc : 'a;  (** the cycle in progress is its channel's last *)
  drq : 'a;  (** the CRTC asks for a byte *)
  scan : 'a;  (** one master clock: the CRTC leaves a displayed position *)
  scan_field : 'a; [@bits 16]  (** its raster, always *)
  scan_row : 'a; [@bits 7]
  scan_line : 'a; [@bits 4]
  scan_column : 'a; [@bits 8]
  scan_char : 'a; [@bits 7]  (** what shows at the position *)
  scan_attr : 'a; [@bits 6]  (** the field attribute in effect *)
  scan_vsp : 'a;
  scan_lten : 'a;
  scan_rvv : 'a;
  scan_hlgt : 'a;
  scan_cursor : 'a;
  fill_buf : 'a;  (** the row buffer the CRTC fills, and the row it is for *)
  fill_field : 'a; [@bits 16]
  fill_row : 'a; [@bits 7]
  frame : 'a;  (** one master clock: a field ends *)
  underrun : 'a;  (** one master clock: the row of the fill begins without its data *)
  unsupported : 'a; [@bits 4]
      (** strobes of accesses that are not modelled: bus, CRTC, PPI, DMA from bit 0 *)
}
[@@deriving hardcaml]
