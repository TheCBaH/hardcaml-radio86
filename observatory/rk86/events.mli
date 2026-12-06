(** The events of an RK observation, each at a master cycle: those of the i8080 models over the CPU
    frames, and the commit stream. JSON lines and text are deterministic functions of the events. *)

type t =
  | Cpu of { first : int option; cycle : int; ev : I8080_trace.Events.t }
      (** [cycle] is the master cycle of the T-state the event ends at (or of the one it names),
          [first] that of the first T-state of a span. The T-state numbers inside [ev] count CPU
          samples. *)
  | Bus of Commits.out

val header : Profile.binding -> string
(** The first line of a JSONL stream: format, binding and profile. *)

val cycle : t -> int

val to_json : t -> string option
(** One object on one line, its kind in ["ev"]; a CPU event is the i8080 object with its master
    cycles after ["ev"]. [None] for the events that are only inputs of other models. *)

val to_text : t -> string option
