(* The roles of the trace profile ["rk86/1"], with their widths: the logical CPU profile of
   [local/manifest.json], then the commit record. A producer's binding is a [string t] of paths, so a
   new role does not compile until every binding names it. *)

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
}
[@@deriving hardcaml]
