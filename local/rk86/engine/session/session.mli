(** What a console does to a machine, and the log of it (format [rk86-session/1]): the single replay
    format. A log is a header and lines timed in master clocks from the origin of the sample stream;
    images are named by digest and travel in a {!Bundle}. *)

val format : string
(** ["rk86-session/1"] *)

type action =
  | Keys of { keys : int64; modifiers : int }  (** The matrix inputs from that clock on. *)
  | Reset  (** RESET for {!reset_clocks} clocks. *)
  | Load of { sha256 : string; entry : int }
      (** RESET, the image of that digest through the loader, then release. [entry] is where the
          launch keys send the program; the machine does not use it. *)
  | Stop  (** The end of the session: no clock runs from it. *)
  | Checkpoint of string

val reset_clocks : int
val load_clocks : int

val digest : string -> string
(** The SHA-256 of an image as supplied, in lowercase hex. The machine zero-fills it to 32 KiB. *)

(** The clocks an action takes, one schedule for the engines, for the live rejection of a request,
    and for {!parse}.

    A [Reset] at clock [c] holds RESET on [c] to [c + reset_clocks - 1]; RESET is low from the
    release clock [r = c + reset_clocks]. A [Load] at [c] holds RESET from [c] and writes byte [k]
    of the image on clock [c + k], so the last byte goes in on [c + load_clocks - 1]; RESET stays
    high for {!reset_clocks} more clocks, and falls at [r = c + load_clocks + reset_clocks]. The
    cold boot is a [Reset] at 0. The window of either is [[c, r]], inclusive: no [Keys], [Reset] or
    [Load] may be stamped in it. *)
module Schedule : sig
  type t

  val initial : t
  (** The cold boot: RESET from clock 0, released at {!reset_clocks}. *)

  val release : action -> at:Rk86_clock.t -> Rk86_clock.t option
  (** The release clock of a [Reset] or [Load] at [at]. Raises [Invalid_argument] past the clock's
      range. *)

  val admit : t -> at:Rk86_clock.t -> action -> (t, string) result
  (** The schedule after [action] at clock [at], or why it is refused: [at] before an earlier
      action, a [Keys], [Reset] or [Load] inside a RESET window or at the clock of other keys it
      would overrule, a [Stop] at the clock of an action that would never run. *)
end

type header = {
  image : string;  (** The digest of the initial image. *)
  rom : string;  (** The ROMs, see {!rom_identity}. *)
  policy : string;
      (** The key delivery policy the session started with, one word. A change of policy is not
          logged: a replay applies the [keys] lines as they are. *)
}

val rom_identity : string
(** The Emu80 pin and the digests of the monitor and the font the machine is built with. *)

type line = { cycle : Rk86_clock.t; action : action }
type t = { header : header; lines : line list }

val print : t -> string
(** The text of the log. *)

val parse : string -> (t, string) result
(** The log of a text, checked as the engines check their actions: the header's fields, lines in
    clock order, the {!Schedule} of every line, and nothing after [stop]. An error names the line. *)

val digests : t -> string list
(** The images the log names: the initial one and those of its loads, once each. *)
