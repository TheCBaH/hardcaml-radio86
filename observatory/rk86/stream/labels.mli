(** The monitor's symbols, generated from [monitor.sym] of the rk86-monitor submodule: names and values
    only (PROVENANCE.md). Most are addresses of code and variables; some are constants. *)

val all : (string * int) list
val address : string -> int option
