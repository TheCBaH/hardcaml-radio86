(** Turns the machine's clocks into a sample stream: decides which of them a tier sends, tags them,
    and writes the batches. Producers that are not Cyclesim-API engines can feed it the same dense
    values. *)

type t

val create : ?start:Rk86_clock.t -> Rk86_observe.Samples.header -> t
(** The first batch begins at clock [start] (default 0). *)

val header : t -> Rk86_observe.Samples.header
val header_bytes : t -> string

val set_tier : t -> Rk86_observe.Samples.tier -> unit
(** As {!Engine.S.set_tier}, between {!finish} and the next {!observe}. *)

val observe : t -> cycle:Rk86_clock.t -> int array -> unit
(** The values of every role ({!Rk86_observe.Samples.roles} [Full]) of the master clock [cycle]
    before its rising edge, with its inputs applied; clocks follow one another. The first clock is
    always sent, and both edges of RESET, and then:
    - [Full]: every clock where a role changes or a strobe (scan, frame, underrun, PPI, bus commit)
      is high;
    - [Console]: the clocks with a scan, frame or underrun strobe, a change of the fill target, a
      PPI strobe or a watched fetch.

    A watched fetch is tagged from the real CPU tick, whether or not the tier sends it. *)

val marker : t -> cycle:Rk86_clock.t -> Rk86_observe.Samples.marker -> unit

val hits : t -> Stop.t -> Stop.t
(** The events of the set that the last clock observed carries. [Accepted_fetch] and [Break] come from
    the fetch phase, which is followed on every clock whatever the set: the first CPU tick with DBIN
    low after DBIN has been high in a fetch whose SYNC had the status [a2], consumed once. RESET and a
    new SYNC abandon a fetch. *)

val stopped : t -> Stop.t -> bool
(** Whether {!hits} is not empty. *)

val set_break : t -> int -> bool -> unit
(** Adds an address to the break set or removes it. *)

val finish : t -> end_:Rk86_clock.t -> string
(** The batch of what was observed and marked since the last, ending before the clock [end_]. *)
