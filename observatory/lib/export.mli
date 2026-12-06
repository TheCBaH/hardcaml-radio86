(** An observation on disk: the manifest as run (naming the trace by SHA-256), the trace itself, the events
    in three renderings, and what is needed to replay them. *)

val jsonl : Manifest.t -> Events.t list -> string
val text : Events.t list -> string

val save :
  ?jsonl:string ->
  ?text:string ->
  ?perfetto:string ->
  ?export:string * string ->
  ?print:out_channel ->
  Manifest.t ->
  Events.t Seq.t ->
  (int, string) result
(** Writes the renderings asked for, each as the events are pulled, and returns the number of events.
    [export] is the export directory and the trace the events were observed from, as in {!write};
    [print] also gets the text. *)

val write : dir:string -> Manifest.t -> trace:string -> Events.t list -> (unit, string) result
(** Writes [dir/manifest.json], a copy of [trace] as [dir/trace.vcd] or [dir/trace.fst] (by content),
    [dir/events.jsonl], [dir/events.txt] and [dir/perfetto.json]. No trace or output is held whole. *)

val copy_trace : dir:string -> trace:string -> (Manifest.trace_ref, string) result
(** A copy of [trace] as [dir/trace.vcd] or [dir/trace.fst] (by content), made if [dir] is not
    there, and what a manifest records of it. *)

val check_trace : dir:string -> Manifest.trace_ref -> (string * string, string) result
(** The path of the recorded trace and the format of its content, once its SHA-256 agrees. *)

val same_bytes : string -> string -> bool

type replayed = {
  differs : string list;  (** The files whose bytes differ; empty: a byte-exact replay. *)
  legacy : bool;
      (** An export without a version whose [trace.fst], recorded as [fst], holds a VCD. *)
}

val replay : dir:string -> (replayed, string) result
(** Reads [dir/manifest.json] and the trace it names, verifies the trace's SHA-256 and format,
    observes it again into temporary files and compares those with the recorded ones, piece by
    piece. *)
