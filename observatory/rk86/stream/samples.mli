(** The sample stream of an RK86 producer (an engine, not a waveform): the master clocks where
    something the observer needs happens, the values of the tier's roles there, and the actions of
    the session, in batches. Format [rk86-samples/2].

    A stream is a header, then batches. A batch covers the clocks [start] to [end_ - 1] ([end_] is
    exclusive, the first clock not yet run) and holds the records and markers in cycle order; a
    marker at a cycle comes before the record of that cycle. A batch with no entries is valid. One
    canonical encoding gives the same bytes for the same entries and splits. *)

val format : string
(** ["rk86-samples/2"] *)

type tier =
  | Full  (** Every role: the CPU pipeline runs. *)
  | Console  (** What the CRTC, PPI 1 and RESET need; [tick] is never set. *)

type header = {
  tier : tier;
  roles : (string * int) list;  (** Name and width of each value of a record, in order. *)
  watch : int list;  (** The addresses whose fetches are tagged. *)
}

val roles : tier -> (string * int) list
(** The roles of a tier, in the order of the profile ([Rk86_observe.Roles]), with their widths. *)

val header : tier:tier -> watch:int list -> header

type tag = Scan | Frame | Underrun | Fill | Ppi | Reset | Fetch | Unsupported

val tags : tag list -> int
(** The bit set of [tags]. *)

val has : int -> tag -> bool

type record = {
  cycle : Rk86_clock.t;
  tags : int;  (** {!tags}. *)
  fetch : int option;  (** The address of a watched fetch: set exactly when [Fetch] is tagged. *)
  values : int array;  (** One for each role of the header. *)
}

type marker =
  | Keys of { applied : Rk86_clock.t; keys : int64; modifiers : int }
      (** The keyboard inputs, from the first clock run with them. *)
  | Reset  (** The console reset the machine. *)
  | Load_start of { sha256 : string }
  | Load_done of { sha256 : string }  (** The image is loaded and RESET falls at this cycle. *)

type entry = Record of record | Marker of { cycle : Rk86_clock.t; marker : marker }

val entry_cycle : entry -> Rk86_clock.t

module Writer : sig
  type t

  val create : ?start:Rk86_clock.t -> header -> t
  (** The first batch begins at [start] (default 0). *)

  val header : t -> string
  (** The encoded header, to write once before the first batch. *)

  val set_header : t -> header -> unit
  (** The header of the batches from the next {!finish} on. Only between batches: no record may be
      waiting, markers may. *)

  val record : t -> record -> unit
  val marker : t -> cycle:Rk86_clock.t -> marker -> unit

  val finish : t -> end_:Rk86_clock.t -> string
  (** The batch of the entries since the last one, ending before the clock [end_]; the next batch
      begins there. Raises [Invalid_argument] for an entry out of order, before the batch's start,
      or not before [end_], and for a value too wide for its role. *)
end

module Reader : sig
  val header : ?pos:int -> string -> (header * int, string) result
  (** The decoded header and the position after it. The header must name the roles of its tier,
      with their widths: an error names the first that differs. *)

  type batch = { start : Rk86_clock.t; end_ : Rk86_clock.t; next : int  (** After the batch. *) }

  val batch : header -> ?pos:int -> string -> f:(entry -> unit) -> (batch, string) result
  (** The batch at [pos]: [f] sees each entry in order. After an error some entries have been seen. *)
end
