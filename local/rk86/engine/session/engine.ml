module type S = sig
  type t

  val create :
    tier:Rk86_stream.Samples.tier ->
    ?watch:int list ->
    ?images:(sha256:string -> string) ->
    image:string ->
    unit ->
    t
  (** The machine under RESET, with [image] (from 0000, zeros after it) in the RAM. [watch] is the
      set of fetch addresses to tag, default {!Rk86_stream.Observe.Watch.monitor}. Clock 0 is the
      first under RESET, which falls at {!Session.reset_clocks}. [images] gives the image of the
      digest a [Load] names, default none. *)

  val header : t -> Rk86_stream.Samples.header

  val header_bytes : t -> string
  (** The encoded header, to write once before the first batch. *)

  val set_tier : t -> Rk86_stream.Samples.tier -> unit
  (** Changes what is sent from the next clock to run; the machine, its queued actions and its
      breakpoints stay. That clock always gives a record, tagged as it would have been anyway, and
      after it the records are those of an engine that had the new tier from boot. The same tier
      changes nothing. Only between runs: {!header} and {!header_bytes} are the new tier's at once,
      so a recorder of the stream cannot span the call. *)

  val apply : t -> Session.action -> unit
  (** Schedules [action] from the next clock to run, {!cycle}, and marks it in the stream. The
      machine does not step. A [Reset] or [Load] zeroes the keyboard from its first clock, which
      marks [Keys] with no keys, before the clock's record; a [Load] marks [Load_start] there and
      [Load_done] on its release clock. [Stop] and [Checkpoint] are for the log and do nothing.
      Raises [Invalid_argument] for an action {!Session.Schedule.admit} refuses, and for a [Load]
      whose image is missing or does not have its digest. *)

  val run : t -> clocks:int -> ?stop:Stop.t -> unit -> string
  (** Steps and observes up to [clocks] (at least 1) master clocks, fewer when a [stop] event ends
      the run: the batch ends right after the first clock that carries it. The batch is encoded as
      {!Rk86_stream.Samples.Writer.finish} gives it. A run may end inside a load, and the next one
      goes on with it. *)

  val hits : t -> Stop.t
  (** The events of the last run's [stop] that fired on the last clock it executed, the final one of
      a run that used all its clocks included: none when nothing did. Every run resets it. *)

  val set_break : t -> int -> bool -> unit
  (** Adds an address (0 to 0xffff) to the break set or removes it. The set takes effect at the
      next run, and an [Accepted_fetch] of an address in it is a [Break]. Raises [Invalid_argument]
      for an address out of range. *)

  val cycle : t -> Rk86_clock.t
  (** The next master clock to run: the exclusive end of the last batch. *)

  val ram : t -> (int -> int) option
  (** The byte at an address, where the engine can read the RAM. *)

  val rom : t -> (int -> int) option
  (** The byte of the monitor ROM at a physical address (0 to 0x7ff, [F800] on the bus), where the
      engine can read it. *)

  val shadowed : t -> bool option
  (** Whether the low window of the bus still maps the ROM, which the first read of the ROM's own
      addresses ends and RESET restores, where the engine can tell. *)

  val close : t -> unit
end

let no_images ~sha256 = invalid_arg ("no image " ^ sha256)

(* the image of a load as the machine takes it: of its digest, zero-filled *)
let load_image ~images ~sha256 =
  let image = images ~sha256 in
  if Session.digest image <> sha256 then
    invalid_arg
      (Printf.sprintf "image %s: the contents have the digest %s" sha256 (Session.digest image));
  Rk86_spec.Ram.image image

let admit schedule ~at action =
  match Session.Schedule.admit schedule ~at action with
  | Ok s -> s
  | Error m -> invalid_arg ("Rk86_engine.apply: " ^ m)
