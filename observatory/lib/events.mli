(** {!I8080_core.Events} and their JSON lines, which like the text are a deterministic function of
    the events. *)

include module type of struct
  include I8080_core.Events
end

val header : Manifest.t -> string
(** The first line of a JSONL stream: format and the manifest's identity. *)

val to_value : t -> Hwfrp_sinks.Json.t option
(** The object of {!to_json}, for a stream that adds members to it. *)

val to_json : t -> string option
(** One JSON object on one line; [None] for the events that are only inputs of other models
    ({!Bus.Start}). *)
