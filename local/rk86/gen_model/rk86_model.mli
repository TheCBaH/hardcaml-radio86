(** The Verilator model of the machine as the sample stub drives it, for every build of it. *)

val ram_member : string
(** The name of the RAM in the model, which the stub takes as [-DRK86_RAM]. *)

val stub : string
(** local/verilog/rk86_samples_stub.cpp *)

val command : string
(** The [verilator --cc] command {!generate} runs. *)

val verilog : unit -> string

val generate : dir:string -> verilog:string -> unit
(** Writes [verilog] and the stub to the directory [dir] and verilates them into [dir/obj]. *)
