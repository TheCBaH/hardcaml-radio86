(** The bindings of the waveform producers, one for each, selected by name. A change that adds,
    renames or removes a signal of a producer changes its binding here in the same commit. *)

val fixture : Profile.binding
(** [observatory/test/rk86_fixture.ml] in Cyclesim. *)

val all : Profile.binding list
val find : string -> (Profile.binding, string) result
