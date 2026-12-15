(** The messages between the page and its worker, [rk86-web/1], and their {!Wire} values: an object
    whose [type] names the message. Clocks cross as decimal strings, exact on every backend. *)

val version : string

type to_worker =
  | Hello of { version : string }
  | Key of { id : int; down : bool; code : string; key : string; shift : bool; ctrl : bool }
      (** A [KeyboardEvent]: its [code] and [key] as they are ({!Web_keys.map}). *)
  | Blur of { id : int }
  | Type of { id : int; text : string }
  | Reset of { id : int }
  | Load of { id : int; tape : string }  (** A hosted tape by name. *)
  | Set_policy of Rk86_console_core.Inject.policy
  | Speed of [ `Max | `Real ]
  | Export of { id : int }

type from_worker =
  | Ready of { version : string; build : string; backend : string }
  | Ack of { id : int; queued : bool }  (** [queued]: it arrived during a tier switch. *)
  | Frame of {
      clock : Rk86_clock.t;  (** The one that ended its field, for a replay to find it. *)
      rows : int;
      columns : int;
      codes : Bytes.t;
      attrs : Bytes.t;
      cursor : (int * int) option;
    }  (** A byte per cell, as {!Cells_log.pack} gives them. *)
  | Status of {
      cycle : Rk86_clock.t;
      rate : float;
      tier : Rk86_stream.Samples.tier;
      policy : Rk86_console_core.Inject.policy;
      state : [ `Running | `Paused | `Switching of float | `Stepping ];
    }
  | Glyphs of Glyph_atlas.t  (** What to draw a {!Frame}'s codes with, after [hello]. *)
  | Note of string
  | Bundle of { name : string; bytes : Bytes.t }  (** A ustar archive ({!Tar}). *)
  | Error of string

val frame : clock:Rk86_clock.t -> Rk86_console_core.Cells.t -> from_worker
val to_worker_wire : to_worker -> Wire.t
val to_worker_of_wire : Wire.t -> (to_worker, string) result
val from_worker_wire : from_worker -> Wire.t
val from_worker_of_wire : Wire.t -> (from_worker, string) result
