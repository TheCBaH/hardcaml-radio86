(** The renderings of the models' records, and the observation of a waveform file through them.
    Their output holds screens, so it belongs under [out/rk86/private]. *)

val header : Profile.binding -> string
(** The first line of the JSON lines: format, binding and profile. *)

val to_json : Analysis.record -> string
(** One object on one line, its kind in ["ev"]. *)

val to_text : Analysis.record -> string list

val timeline : Analysis.record Seq.t -> Hwfrp_sinks.Chrome_trace.event Seq.t
(** The Perfetto events of the records as they are pulled, time in master cycles: spans for the
    monitor's phases and routines, the fields and the DMA rows, instants for the rest. *)

val models :
  ?ram:string -> Profile.binding -> trace:string -> dir:string -> (Observe.stats, string) result
(** Observes the waveform file and writes [models.jsonl], [models.txt] and [perfetto.json] (time in
    master cycles) into [dir], each as the events are pulled. *)

type at =
  | Cycle of int  (** The field being scanned then, or the next. *)
  | Frame of int  (** By its number. *)

val screen :
  ?ram:string ->
  ?vram:bool ->
  Profile.binding ->
  Hwfrp.Trace.t ->
  at ->
  (string list, string) result
(** The text of a completed field; with [vram], of the video RAM at the master cycle asked for, or as
    the frame's end left it. *)
