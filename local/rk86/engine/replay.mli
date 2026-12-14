(** Drives an engine from a session log, with no injector: the lines are applied as logged, at their
    clocks, and the run ends exactly at [stop]. *)

type summary = {
  checkpoints : (string * Rk86_clock.t) list;  (** Each checkpoint of the log with its clock. *)
  end_ : Rk86_clock.t;  (** The exclusive end cycle: the clock of [stop]. *)
}

val run :
  (module Engine.S) ->
  tier:Rk86_observe.Samples.tier ->
  ?watch:int list ->
  ?slice:int ->
  Bundle.t ->
  on_batch:(string -> unit) ->
  (summary, string) result
(** Runs the engine in batches of at most [slice] clocks (default 250,000), each given to
    [on_batch], from the initial image of the log, to its [stop]. The images come from the bundle,
    already verified; an error is a log without [stop], or for other ROMs than the machine's. The
    stream's header is {!Rk86_observe.Samples.header} [~tier ~watch]. *)
