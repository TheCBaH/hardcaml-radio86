(** When the registers after an instruction are read. *)

type t =
  | Fetch_t1
      (** The registers after an instruction are read in the [T1] sample of the next instruction's fetch. On
          vm80a that is too early: a jump has not loaded [PC] and an ALU result has not reached the flags. *)
  | Fetch_accepted
      (** They are read in the sample that accepts the next opcode (T3 without waits), where vm80a has
          written back the previous instruction. [PC] is then the fetch address plus one; the model reports
          the address on the bus. *)
