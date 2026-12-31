(** The key injector: a pure state machine that turns requests for keys into {!Rk86_session.Session}
    key actions, from what the guest does. Events come from {!Rk86_session.Decode} (the watch set
    {!Rk86_stream.Observe.Watch.monitor} at least). All times are master clocks.

    The loop runs the engine to {!stop}, never past {!next_deadline}, decodes the batch and calls
    {!step} with [now] the exclusive end of the batch, the clock at which the actions it gives are
    applied. At one boundary the events come first, then the deadlines that have expired, then the
    requests. *)

type key = { key : Rk86_spec.Keys.key; shift : bool; ctrl : bool }

val key : ?shift:bool -> ?ctrl:bool -> string -> key
(** A key by its name in {!Rk86_spec.Keys}; [shift] and [ctrl] are pressed with it. *)

val name : key -> string

type policy =
  | Monitor
      (** One key at a time, pressed at a fresh wait for a key and released when the monitor has it
          (design 7.3). A release is of no use to it. *)
  | Game
      (** Presses and releases pass through, several keys at a time. A release that comes before
          the key's first qualifying read waits for it, and a new press before that read cancels it;
          a [Tap] is held for a window after that read, a repeated one extends it; a key never read
          is released after a bound, which for a config with [releases] starts at its release. *)

type wait = Down | Up

type request =
  | Tap of key  (** A key typed with no release of its own: legacy input. *)
  | Press of key
  | Release of key
  | Down of { physical : key; monitor : key option }
      (** A key of a host keyboard going down, with what it means to each policy, chosen by the
          policy at the boundary: in [Game] a [Press] of [physical], in [Monitor] a [Tap] of
          [monitor], if any. *)
  | Up of key  (** In [Game] a [Release]; nothing in [Monitor]. *)
  | Repeat of key
      (** A host key that is still down, as its auto-repeat says it: in [Game] a [Press] of a key
          that is not held, so that one let go by a RESET or a policy change comes back; nothing for
          a held one, and nothing in [Monitor]. A browser repeats only the last key pressed, so of
          two keys held through a RESET only that one comes back. *)
  | Reset
  | Load of { sha256 : string; entry : int }
  | Launch of key list
      (** Monitor keys typed after the [Load] requested before it at the same boundary, only if that
          load was taken: a refused one leaves the monitor alone. With [game_on_launch] the policy
          becomes [Game] when the guest has taken the last of them. *)
  | Start of key list  (** The same keys for a program already in the image, as with [--load]. *)
  | Policy of policy
      (** That policy from this boundary: whatever is held or queued is released and dropped, and a
          launch under way no longer selects one. A [Reset] or [Load] selects [Monitor]. *)

type config = {
  boot : int;  (** The boot deadline, from the release of RESET. *)
  admit : int;  (** T_admit: the wait of a key at the head of the queue for a fresh poll. *)
  mon : int;  (** T_mon: each of the down and up waits of a key. *)
  drain : int;  (** T_drain: a drain that goes unended this long is reported. *)
  scans : int;  (** M: scans that must not see a released key before the next press. *)
  fallback : int;  (** The game policy's T: a key not read in this time is released. *)
  hold : int;  (** The game policy's hold window for a [Tap]. *)
  game_on_launch : bool;  (** The keys of a [Launch] or [Start] end in the [Game] policy. *)
  releases : bool;
      (** The host reports every release, or a blur: a held key waits for its release however long
          it is not read. Without it a release may be lost, so an unread key is let go after
          [fallback]. *)
}

val ms : int -> int
(** Emulated milliseconds, in master clocks. *)

val default : config

type what =
  | Accepted of { key : string; by : int }  (** The guest took the key; [by] is the address. *)
  | Late of { key : string; by : int }  (** The completion of a key already released. *)
  | Timeout of { key : string; wait : wait }
  | Dropped of { key : string; why : string }
  | Boot_failed of { dropped : int }
  | Stalled of { key : string }  (** A drain with no watched fetch. *)
  | Refused of string
  | Game_keys  (** A launch's last key was taken: the program has the keys now. *)
  | Unmodelled of string
      (** The program used something of a device, one of {!Rk86_stream.Events.device_names}, that
          is not modelled. The loop gives it, not {!step}. *)

type note = { cycle : Rk86_clock.t; what : what }

val note_to_string : note -> string

type out = { actions : Rk86_session.Session.action list; notes : note list }
type t

val create : ?config:config -> unit -> t
(** The cold boot: RESET from clock 0, released at {!Rk86_session.Session.reset_clocks}. *)

val with_config : t -> config -> t
(** New constants from now on; the deadlines already set stand. *)

val step :
  ?final:bool ->
  t ->
  now:Rk86_clock.t ->
  events:Rk86_stream.Events.t list ->
  requests:request list ->
  t * out
(** One boundary, with the batch's [events] in cycle order and the [requests] due at [now]. Every
    action is applied at [now]; at most one Reset, Load or Keys is given. With [final], [now] is the
    clock of the session's stop, which the schedule refuses at the clock of an action: nothing is decided
    and nothing is given. *)

val advance : t -> now:Rk86_clock.t -> t * out
(** [step] with no events and no requests. *)

val stop : t -> Rk86_session.Stop.t
(** What the engine's next run should stop at. *)

val next_deadline : t -> Rk86_clock.t option
(** The earliest clock at which something expires: the run must not go past it. *)

(** {2 For tests and status} *)

val sent : t -> int64 * int
(** The keyboard inputs the injector has applied. *)

val policy : t -> policy
val phase : t -> string
val queued : t -> int

val launch_keys : int -> key list
(** [G], the entry as hex digits and Enter: what the monitor takes to start a program there. *)
