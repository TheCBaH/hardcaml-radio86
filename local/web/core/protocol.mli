(** The messages between the page and its worker, [rk86-web/1], and their {!Wire} values: an object
    whose [type] names the message. Clocks cross as decimal strings, exact on every backend. *)

val version : string

type step_kind = Debug.step_kind = Tstate | Instr | Frame
type view = Rk86_console_core.Loop.mem_view = Physical | Cpu

type stop_report = Debug.stop_report =
  | Target of Rk86_session.Stop.t
  | Interrupted of { target : step_kind option; by : Rk86_session.Stop.t }
  | Exhausted of { budget : int }
  | Paused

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
  | Debug of bool
      (** On: the machine goes to the [Full] tier and stops. Off: it goes back to [Console] and runs. While
          a switch is in flight, the opposite one cancels it. *)
  | Pause  (** Ends the command under way. *)
  | Run of { budget : int option }  (** To a breakpoint, or the end of the budget in clocks. *)
  | Step of { kind : step_kind; budget : int option }
  | Break of { addr : int; on : bool }
  | Mem of { addr : int; len : int; view : view }
      (** [len] bytes from [addr], within 0 to 0x10000. *)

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
      state : [ `Running | `Paused | `Switching of float | `Stepping | `Failed ];
    }
  | Glyphs of Glyph_atlas.t  (** What to draw a {!Frame}'s codes with, after [hello]. *)
  | Note of string
  | Bundle of { name : string; bytes : Bytes.t }  (** A ustar archive ({!Tar}). *)
  | Debug_state of {
      snapshot : Rk86_session.Decode.snapshot option;
      trail : string list;  (** The last instructions, oldest first. *)
      events : string list;  (** The last events of the CPU, the bus and the PPI, oldest first. *)
      report : stop_report option;  (** Why the machine stopped, if a command ended. *)
      clock : Rk86_clock.t;
    }
  | Mem_data of { addr : int; view : view; bytes : Bytes.t; tags : Bytes.t }
      (** A byte and a tag for each address, from [addr] up: tag 0 for a byte (any value, zero too), 1 for
          I/O and 2 for unavailable, the byte of which is zero. *)
  | Error of string

val frame : clock:Rk86_clock.t -> Rk86_console_core.Cells.t -> from_worker
val to_worker_wire : to_worker -> Wire.t
val to_worker_of_wire : Wire.t -> (to_worker, string) result
val from_worker_wire : from_worker -> Wire.t
val from_worker_of_wire : Wire.t -> (from_worker, string) result
val mem_data : addr:int -> view:view -> Rk86_console_core.Loop.mem_byte array -> from_worker

val mem_bytes : bytes:Bytes.t -> tags:Bytes.t -> Rk86_console_core.Loop.mem_byte array
(** The addresses of a {!Mem_data}, one for each byte. *)
