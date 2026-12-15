(** {!Rk86_console_core.Pacer} on the wall clock. *)

include module type of struct
  include Rk86_console_core.Pacer
end

val create :
  ?now:(unit -> float) ->
  ?sleep:(float -> unit) ->
  ?budget_ms:float ->
  ?speed:speed ->
  cycle:Rk86_clock.t ->
  unit ->
  t
(** By default the wall clock in milliseconds (kept from going backwards) and [Unix.sleepf]. *)
