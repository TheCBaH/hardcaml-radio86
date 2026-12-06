(** The values of every role of a master clock, as the producers of the sample stream take them from
    a Cyclesim-API simulation. *)

val reader : rst_in:Hardcaml.Bits.t ref -> Hardcaml.Bits.t ref Rk86.Top.O.t -> int array -> unit
(** [reader ~rst_in o dense] fills [dense], in the order of {!Rk86_observe.Samples.roles} [Full],
    with the values the refs hold: the machine's outputs before the clock's edge, and its RESET.
    Where each role lives is that of {!Rk86_observe.Bindings.top}. *)
