(** {!Rk86_stream.Events} and their JSON lines, which like the text are a deterministic function of
    the events. *)

include module type of struct
  include Rk86_stream.Events
end

val header : Profile.binding -> string
(** The first line of a JSONL stream: format, binding and profile. *)

val to_json : t -> string option
(** One object on one line, its kind in ["ev"]; a CPU event is the i8080 object with its master
    cycles after ["ev"]. [None] for the events that are only inputs of other models. *)
