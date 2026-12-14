val run : unit -> unit
(** Computes clocks past 2{^32}, parses a generated tape, runs one round of the console's loop over a
    scripted engine that draws one frame and takes the tape's load, bundles the session, and then
    runs the {e fixtures} past 2{^31} and 2{^32}. The same lines on every backend. *)
