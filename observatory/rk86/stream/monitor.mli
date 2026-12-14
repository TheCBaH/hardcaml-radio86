(** What the monitor is doing, from the instructions the CPU models read, the writes to its variables
    at 7600-7652 and the symbols of {!Labels}.

    Phases: the cold start, the prompt, input of a line into the buffer at 7633-7652, its parse, a
    command, the program the [G] command enters through the jump at 7626, and the return from a
    breakpoint, which is the [RST 6] that [G] plants at its second parameter, through 0030 to
    [RETURN_ADDRESS], where the byte is put back. A call of a monitor routine from the program is not
    a return: only the breakpoint, the prompt and the cold start end it. [M] and [X] read lines of
    their own within their command.

    A routine is the span from a call or restart to the instruction that raises SP above it, by its
    return or by loading SP. Nothing is a phase until its first anchor is fetched. *)

type phase =
  | Boot
  | Prompt
  | Line_input
  | Parse
  | Command of char  (** By the first character of the line. *)
  | User of int  (** The address the program was entered at. *)
  | Breakpoint_return of int option  (** The address of the [RST 6], when it was one. *)

val phase_name : phase -> string

type line_end = Enter | Dot

type out =
  | Phase of { cycle : Rk86_clock.t; phase : phase }  (** From the first fetch of its anchor. *)
  | Routine of {
      name : string;  (** The symbol at its address, or the address in hex. *)
      addr : int;
      first : Rk86_clock.t;
      last : Rk86_clock.t;
      depth : int;  (** Routines open around it. *)
      returned : bool;  (** [false]: cut off by RESET or the end of the capture. *)
    }
  | Line of { cycle : Rk86_clock.t; text : string; ended : line_end }
      (** The line buffer as the input ends; [text] up to the carriage return, bytes that are not
          printable ASCII as [\xNN]. *)
  | Command_line of {
      cycle : Rk86_clock.t;
      letter : char;
      parameters : (int option * int option * int option) option;
          (** At 7627-762c; [None] for the commands that take none. *)
      second : bool option;  (** The flag at 762d: a second parameter was typed. *)
    }
  | Refused of { cycle : Rk86_clock.t }  (** The monitor prints its error mark. *)
  | Planted of { cycle : Rk86_clock.t; addr : int; saved : int option }  (** A breakpoint. *)
  | Restored of { cycle : Rk86_clock.t; addr : int; value : int option; original : bool }
      (** The write to a planted breakpoint on return from it. *)
  | Cursor of { cycle : Rk86_clock.t; addr : int option; x : int option; y : int option }
      (** At 7600 and 7602, after the instruction that changes them. *)
  | Ruslat of { cycle : Rk86_clock.t; rus : bool option }  (** At 7606. *)

type t

val init : ?ram:string -> unit -> t
(** [ram] is the image from 0000 the run started from. *)

val step : t -> Events.t -> t * out list

val finish : t -> t * out list
(** The routines still open. *)

val byte : t -> int -> int option
(** The memory below 8000 as the image and the writes leave it. *)
