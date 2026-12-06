(** Lockstep of a Radio-86RK capture against Rivet's model of the 8080, on {!Rk_mem}. The
    instructions are those the CPU models read from the pins. Instruction by instruction, each
    transfer of the model has its commit record, with its address and byte, and each of the CPU's
    records its transfer; the writes above the RAM are also in the same order. The ROM and the RAM
    are the model's own: only a device read takes the byte its record shows. The second master's
    writes reach the model's RAM where its records fall between the CPU's, and its reads are checked
    against it.

    Each RESET starts the model again at 0000, with the registers the core clears and the RAM as it
    is; an instruction it cut short is left out, and what that committed stays. HOLD time is counted
    apart from READY waits. *)

type counts = {
  shadow_reads : int;
  rom_reads : int;
  ram_reads : int;
  ram_writes : int;
  device_reads : int;
  device_writes : int;
  open_reads : int;
  master_reads : int;  (** The second master's, as are the writes. *)
  master_writes : int;
}

type report = {
  lockstep : I8080_trace.Lockstep.report;
      (** Over every epoch. A difference the commit records show is named [shadow read], [rom read],
          [ram read], [ram write], [device read], [device write], [device write order], [open read],
          [master read] or [commit]. *)
  epochs : int;  (** Runs of the model from 0000. *)
  cut : int;  (** Instructions a RESET cut short. *)
  counts : counts;  (** The transfers that agree with their records. *)
  device_writes : (int * int) list;  (** The model's writes above the RAM, in order. *)
  ram_differs : (int * int * int option) option;
      (** The first RAM address where the model, after the last instruction run, differs from the
          baseline under the write records up to there: address, model, records. *)
}

val known : (int * string * string) list
(** The classified difference of the core: XTHL's write order. *)

val run :
  ?plant:I8080_trace.Lockstep.plant ->
  ?all:bool ->
  rom:string ->
  ?ram:string ->
  Observe.capture ->
  report
(** [rom] is the 2 KiB monitor the machine runs, [ram] what its RAM held when the capture began
    (zeros without it and after it). *)

val run_trace :
  ?plant:I8080_trace.Lockstep.plant ->
  ?all:bool ->
  rom:string ->
  ?ram:string ->
  Profile.binding ->
  Hwfrp.Trace.t ->
  (report, string list) result
(** {!run} on a waveform as {!Observe.with_events} reads it, with the same report. Nothing of the
    capture is held: what stays in memory is the instruction being compared and the T-states, bus
    records and events from it on to the next instruction. *)
