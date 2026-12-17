(** The Verilator model of the machine as the sample stub drives it, for every build of it. *)

val ram_member : string
(** The name of the RAM in the model, which the stub takes as [-DRK86_RAM]. *)

val stub : string
(** local/verilog/rk86_samples_stub.cpp *)

val command : string
(** The [verilator --cc] command {!generate} runs. *)

val rom_members : string * string
(** The names of the monitor and the font in a loadable model, which the stub takes as [-DRK86_MONITOR]
    and [-DRK86_FONT]. *)

val verilog : ?roms:Rk86.Top.roms -> unit -> string
(** The circuit of {!Rk86.Top.circuit_loaded}. *)

val rom_header : ?roms:Rk86.Top.roms -> unit -> string
(** What the stub includes as [rk86_rom.h]. For [Constant], the monitor of {!Rk86.Roms} as the C array
    [rk86_rom_bytes]; it raises [Failure] when its SHA-1 is not the expected one. For [Loadable], the
    SHA-1 of the monitor (Emu80's file and as restored) and of the font, and no bytes. *)

val generate : ?roms:Rk86.Top.roms -> dir:string -> verilog:string -> unit -> unit
(** Writes [verilog], the stub and the monitor's header to the directory [dir] and verilates them into
    [dir/obj]. *)
