(** The Verilator model of the machine as the sample stub drives it, for every build of it. *)

val ram_member : string
(** The name of the RAM in the model, which the stub takes as [-DRK86_RAM]. *)

val stub : string
(** local/verilog/rk86_samples_stub.cpp *)

val command : string
(** The [verilator --cc] command {!generate} runs. *)

val verilog : unit -> string

val rom_header : unit -> string
(** The monitor of {!Rk86.Roms} as the C array [rk86_rom_bytes], which the stub includes as
    [rk86_rom.h]. Raises [Failure] when its SHA-1 is not the expected one. *)

val generate : dir:string -> verilog:string -> unit
(** Writes [verilog], the stub and the monitor's header to the directory [dir] and verilates them into
    [dir/obj]. *)
