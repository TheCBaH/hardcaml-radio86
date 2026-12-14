(** The console's commands over an engine: the interactive terminal, the headless run, and the replay of
    a session. They hold no policy of their own; {!Loop} runs the machine. *)

type measure = {
  clocks : int;  (** Master clocks of the loop. *)
  wall_ns : int;  (** The wall time of those, with the terminal and the renderer in. *)
  rounds : int;
  engine_ns : int;  (** In those, the engine run and the decoding. *)
  round_ns : int;
      (** The whole of the loop's rounds, with the poll and the rendering of the scans. *)
  draw_ns : int;  (** Drawing the cells into the terminal's bytes. *)
  write_ns : int;  (** Writing them. *)
  pace_ns : int;  (** The pacer, sleeps included. *)
  keys : int;  (** Key presses measured. *)
  missed : int;  (** Presses that showed no scan or no changed frame within the bound. *)
  scan_ns : int list;  (** From the terminal byte to the first scan that sees the key. *)
  frame_ns : int list;  (** And to the first changed frame. *)
  input : string;  (** The keyboard mode the terminal negotiated: [kitty, flags N] or [legacy]. *)
}

val summary : engine:string -> measure -> Rk86_summary.t
(** The case [console_loop_<engine>]: counts, with the median and the greatest of each latency. *)

val log_measure : dir:string -> engine:string -> measure -> unit
(** Appends the figures, one line per press, to [<dir>/<engine>.log]; [dir] is made. *)

type headless = {
  cycle : Rk86_clock.t;
  frames : int;  (** Complete frames seen. *)
  written : int;  (** Frame files written. *)
  last : Rk86_observe.Raster.frame option;  (** The last complete frame. *)
  measure : measure;
}

val screen_text : Rk86_observe.Raster.frame -> string list
(** The glyphs of the frame, a line a row. *)

val screen_hash : Rk86_observe.Raster.frame -> string
(** SHA-256 of {!screen_text}. *)

module Make (E : Rk86_engine.Engine.S) : sig
  val headless : ?frames_dir:string -> Loop.Make(E).t -> stop_at:Rk86_clock.t -> headless
  (** Runs the loop to [stop_at], with the frames written under [frames_dir] (a text file for each
      change of the screen, at most 5,000). *)

  val interactive :
    ?kitty:Term.Kitty.mode ->
    ?on_save:(Loop.Make(E).t -> (string, string) result) ->
    ?lenient:bool ->
    ?speed:Pacer.speed ->
    Loop.Make(E).t ->
    measuring:bool ->
    measure option
  (** The terminal on stdin and stdout, until Ctrl-] q or the end of the input. [on_save] is the
      Ctrl-] w command: it gives the note to show. Ctrl-] l asks for the file of a tape ({!Rk86.Tape},
      [lenient] as for [parse]) and loads it into the running machine, then starts it. The loop is paced to real
      time ({!Pacer}), starting at [speed] (100 %); Ctrl-] s cycles it, and the status line shows it. Ctrl-] g changes between the monitor's key policy and the game's,
      which the status line shows too; a launch ends in the game's by itself, a reset or a load in the monitor's. Raises [Unix.Unix_error] when stdin is no terminal. *)

  val replay :
    ?on_record:(Rk86_observe.Analysis.record -> unit) ->
    tier:Rk86_observe.Samples.tier ->
    Rk86_engine.Bundle.t ->
    (Rk86_clock.t * int * string, string) result
  (** The end clock, the number of events and the SHA-256 of their text, from a replay with no
      injector, which is the same on every engine. [on_record] sees the models' records, in order. *)
end
