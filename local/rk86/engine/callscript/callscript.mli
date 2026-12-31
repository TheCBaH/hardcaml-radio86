(** A call script is the operations of the engine's C ABI (local/verilog/rk86_samples_stub.cpp),
    one a line. A driver runs them and prints one line per operation with everything it returned,
    batches and memory by their digest, so that two builds of the engine agree exactly when their
    outputs are equal. *)

type op =
  | Create of {
      tier : Rk86_stream.Samples.tier;
      keep : int list;  (** The index of each role the tier sends among those of [Full]. *)
      watch : int list;
      image : string option;  (** A file next to the script; none is a zero RAM. *)
    }
  | Tier of { tier : Rk86_stream.Samples.tier; keep : int list }
      (** As [Create]'s; an index the engine does not have is refused. *)
  | Stage of { sha256 : string; image : string }
  | Action of { cycle : Rk86_clock.t; kind : int; a : int64; b : int64 }
  | Run of { clocks : int; stop : int }  (** [stop] is a mask of {!Rk86_session.Stop.bit}. *)
  | Break of { addr : int; on : bool }
  | Ram of { addr : int; len : int }
  | Rom of { addr : int; len : int }  (** Of the monitor, by its physical address. *)
  | Shadowed
  | Seed of Rk86_clock.t  (** Of a test build of the engine. *)
  | Close

val print : op -> string
(** The line of an operation, without its end. *)

val parse : string -> (op list, string) result
(** The operations of a script. An error names the line. *)

module type Abi = sig
  type engine

  val roles : unit -> string

  val create :
    tier:Rk86_stream.Samples.tier -> keep:int list -> watch:int list -> image:string -> engine

  val set_tier : engine -> tier:Rk86_stream.Samples.tier -> keep:int list -> int
  val stage : engine -> image:string -> sha256:string -> int
  val action : engine -> cycle:Rk86_clock.t -> kind:int -> a:int64 -> b:int64 -> int
  val run : engine -> clocks:int -> stop:int -> string
  val hits : engine -> int
  val break : engine -> addr:int -> on:bool -> int
  val cycle : engine -> Rk86_clock.t
  val ram : engine -> int -> int
  val rom : engine -> int -> int
  val shadowed : engine -> int
  val seed : engine -> cycle:Rk86_clock.t -> unit
  val close : engine -> unit
end

type reply = {
  line : string;
  bytes : string;  (** What the line digests, empty when it has no digest. *)
}

module Make (A : Abi) : sig
  type t

  val create : images:(string -> string) -> t
  (** [images] is the content of a file a script names. *)

  val step : t -> op -> reply
  (** Runs one operation and records it. Raises [Invalid_argument] for one that needs an engine
      before [Create] or after [Close]. *)

  val cycle : t -> Rk86_clock.t

  val script : t -> string
  (** The operations run so far, as a script. *)
end

(** The same script over an engine's own interface, to compare its adapters. Lines hold what the
    interface gives: no role names, stage indices or return codes. *)
module type Seeded = sig
  include Rk86_session.Engine.S

  val seed : t -> Rk86_clock.t -> unit
  (** Moves a test build to a later clock without stepping the machine. *)
end

type caps = { ram : bool; rom : bool; shadow : bool }
(** The memory accessors a run requires of an engine: a [true] one that the engine lacks fails the
    run, and so does a [false] one that it has. *)

val all_caps : caps

module Adapter (E : Seeded) : sig
  type t

  val create : ?caps:caps -> images:(string -> string) -> unit -> t
  (** [caps] is {!all_caps} by default. *)

  val step : t -> op -> reply
  (** Runs one operation. A read of memory the run expects absent says so ([ram unavailable]).
      An action must be at the engine's clock; a kind or an image index the
      engine cannot be asked for is refused without a call, and a run is cut to the longest an
      engine takes. *)
end
