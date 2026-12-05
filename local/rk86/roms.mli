(** The Radio-86RK's ROMs, generated at build time from the Emu80 submodule ([gen/gen_roms.ml] checks
    them). Their bytes belong in no committed file and no published output: PROVENANCE.md. *)

val monitor : string
(** The 2 KiB monitor, at [F800]. *)

val font : string
(** The 1 KiB character generator: eight lines for each of 128 codes, bit 5 the leftmost dot, a 0 a
    lit dot. *)

val monitor_sha1 : string
val font_sha1 : string
