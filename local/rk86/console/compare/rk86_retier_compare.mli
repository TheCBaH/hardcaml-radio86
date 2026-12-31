(** A loop switched in place at clock [c] against one that had the new tier from boot. The CPU
    pipeline starts anew at [c], so T-state and instruction numbers are left out, as are CPU spans
    that began before [c], notes before the first whole instruction and, in [Full], the DMA handshake
    of the switch, and the CPU's report of a RESET that was high at the switch. *)

val events :
  c:Rk86_clock.t ->
  to_:Rk86_stream.Samples.tier ->
  live:Rk86_stream.Events.t list ->
  reference:Rk86_stream.Events.t list ->
  string list * string list
(** The lines of each to compare, of the events since the switch. *)

val snapshot :
  c:Rk86_clock.t -> Rk86_session.Decode.snapshot option -> Rk86_session.Decode.snapshot option
(** The reference's, as the switched loop has it: none until a fetch is accepted after [c]. *)
