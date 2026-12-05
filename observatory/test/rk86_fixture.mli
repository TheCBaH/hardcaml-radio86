(** The S1p trace fixture: a counter that plays a table of signal values, one row for each master
    clock, written with [Vcd.wrap] and bound by {!Rk86_observe.Bindings.fixture}. A T-state is
    {!period} master clocks, its CPU tick in the last. *)

type commit = { write : bool; addr : int; data : int; dma : bool }

type ppi = { read : bool; write : bool; pa : int; pb : int; pc : int }
(** The strobes and pins of PPI 1. *)

type dma = { hrq : bool; dack : int; tc : bool }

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
}

val period : int
val idle : row

val tstate : row -> row list
(** The master clocks of a T-state with these pins. *)

val at : int -> (row -> row) -> row list -> row list
(** Changes one master clock of a list of rows. *)

(** The T-states of machine cycles. A read commits in the tick that ends its T2, a write in the tick
    that ends its T3. *)

val reset : row list
val fetch : pc:int -> int -> row list
val write : pc:int -> addr:int -> int -> row list

val vcd : row list -> string
(** The waveform of a run over the rows, in a new temporary file. *)
