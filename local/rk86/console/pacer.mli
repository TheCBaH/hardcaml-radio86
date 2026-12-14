(** Real-time pacing of the console (design 9). Elapsed master clocks are compared with a monotonic
    deadline at 16 M clocks a second, times the speed. Ahead of it the loop sleeps; behind it by more
    than a budget, the lag is dropped and the machine runs as fast as it can, never faster than the
    rate to make it up. The pacer reads the wall time and sleeps only: it never changes what the engine
    runs, so a session log does not depend on it. *)

type speed =
  | Real  (** 100 %. *)
  | Times of int  (** [Times n] runs at n times real time. *)
  | Max  (** No limit. *)

val speed_to_string : speed -> string
(** ["100%"], ["x4"] or ["max"]. *)

val next : speed -> speed
(** The Ctrl-] s cycle: 100 %, x2, x4, max, and round again. *)

val clock_hz : int
(** Master clocks a second at 100 %: 16 M. *)

type t

val create :
  ?now:(unit -> float) ->
  ?sleep:(float -> unit) ->
  ?budget_ms:float ->
  ?speed:speed ->
  cycle:Rk86_clock.t ->
  unit ->
  t
(** [now] gives milliseconds and [sleep] waits that many; by default the wall clock (kept from going
    backwards) and [Unix.sleepf]. [budget_ms] (10) is the wall time one slice should take, and the lag
    that is tolerated. Starts at [cycle], at [speed] [Real]. *)

val speed : t -> speed

val set_speed : t -> cycle:Rk86_clock.t -> speed -> unit
(** The deadline restarts at [cycle]. *)

val slice : t -> int
(** The master clocks to run next: what takes [budget_ms] at the measured throughput, and at most what
    [budget_ms] is at the speed asked. *)

val after_round : t -> cycle:Rk86_clock.t -> clocks:int -> ms:float -> unit
(** After a round that ran [clocks] in [ms] of compute and left the machine at [cycle]: updates the
    throughput, then sleeps up to the deadline, or drops the lag. *)

val percent : t -> int
(** Machine time as a percentage of the wall time, over the last half second or so (100 is real
    time). *)

val label : t -> string
(** For the status line: the percentage, and the speed when it is not [Real], as ["210% x2"]. *)
