(** An RK observation on disk: [manifest.json] (the profile, the binding as it was run and the
    trace's SHA-256), the trace, [events.jsonl] and [events.txt]. Replay reads the binding from the
    manifest, not from the compiled ones. *)

val observe :
  ?jsonl:string ->
  ?text:string ->
  ?export:string ->
  ?print:out_channel ->
  Profile.binding ->
  trace:string ->
  (Observe.stats, string) result
(** Observes the waveform file and writes the renderings asked for as the events are pulled;
    [export] is a bundle directory. A binding that does not resolve writes nothing. *)

val replay : dir:string -> (string list, string) result
(** Observes the bundle's trace again, once its SHA-256 and format agree, and returns the files
    whose bytes differ: empty for a byte-exact replay. *)
