(** The throughput of an engine from RESET, through the adapter and the sample decoder. *)

type t = {
  clocks : int;  (** master clocks run *)
  records : int;  (** sample records the engine sent *)
  engine_ns : int;  (** time in {!Engine.S.run} *)
  decode_ns : int;  (** time in the sample decoder *)
}

val run : (module Engine.S) -> tier:Rk86_observe.Samples.tier -> clocks:int -> t
(** Runs [clocks] master clocks in batches of one slice, decoding each. The engine is closed. *)

val tier_name : Rk86_observe.Samples.tier -> string
(** ["full"] or ["console"]. *)

val summary : engine:string -> tier:Rk86_observe.Samples.tier -> t -> Rk86_summary.t
(** The case [console_bench_<engine>_<tier>], with the counts of the run; matched. *)

val rates : t -> float * float * float
(** Clocks per second of the engine alone, clocks per second with decoding, records per second. *)
