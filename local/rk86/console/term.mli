(** The console's terminal: raw mode, the alternate screen and the kitty keyboard mode, all restored on
    every way out (exit, an exception, SIGINT, SIGTERM, SIGHUP); non-blocking input through
    [Unix.select]; the size and SIGWINCH. Plain ANSI, no terminal library. *)

module Parser = Term_parser
module Kitty = Term_kitty

type t

val start :
  ?input:Unix.file_descr ->
  ?output:Unix.file_descr ->
  ?kitty:Kitty.mode ->
  ?esc_timeout:float ->
  ?probe_timeout:float ->
  unit ->
  t
(** Raw mode, the alternate screen, then the kitty negotiation and a query of the size, which settle
    while {!poll} runs. Defaults: stdin, stdout, [Auto], 25 ms, 200 ms. Raises [Unix.Unix_error] when
    [input] is no terminal. *)

val stop : t -> unit
(** Pops the keyboard mode, leaves the alternate screen and restores the terminal; idempotent. *)

val run : ?kitty:Kitty.mode -> ?esc_timeout:float -> ?probe_timeout:float -> (t -> 'a) -> 'a
(** [start] on stdin and stdout, then [stop] however the function ends. *)

val write : t -> string -> unit

val poll : ?timeout:float -> t -> Parser.event list
(** The key events that [timeout] seconds (none by default) of waiting for input bring. The
    terminal's replies go to the negotiation and the size, and are not returned. *)

val settle : t -> Parser.event list
(** Polls until the negotiation ends, which takes at most two probe timeouts; the key events typed
    meanwhile. *)

val keys : t -> Kitty.keys option
(** The negotiated mode, [None] while it runs. *)

val size : t -> int * int
(** Rows and columns: the last report of the terminal, else [LINES] and [COLUMNS], else 24 by 80. *)

val take_winch : t -> bool
(** Whether SIGWINCH came since the last call; if so, a new report of the size is on its way. *)

val eof : t -> bool
(** The input ended. *)
