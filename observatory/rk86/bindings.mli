(** The signal registry of the waveform producers: a binding for each, selected by name, and the
    ports of its top that the binding leaves unobserved. A change that adds, renames or removes a
    signal of a producer changes its entry here in the same commit; [make signals-check] compares
    each entry with a waveform of the producer. *)

val fixture : Profile.binding
(** [observatory/test/rk86_fixture.ml] in Cyclesim. *)

val top : Profile.binding
(** [local/rk86/top.ml] in Cyclesim. *)

val top_verilator : Profile.binding
(** [local/rk86/top.ml] as Verilog under Verilator, with [local/verilog/rk86_bench_main.cpp]. *)

val registry : (Profile.binding * I8080_trace.Registry_check.ports) list
val all : Profile.binding list
val find : string -> (Profile.binding, string) result
