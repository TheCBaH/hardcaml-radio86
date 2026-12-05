(* Every opcode as plain data: its bus-visible machine cycles and, for each, what the cycle does when it
   ends (a micro-operation) and what a write puts on the data bus. [Core] builds its sequencing ROM from
   this table and has no other knowledge of the opcodes; the tests compare it with Rivet's timing table.

   Cycles are the ones the pins show (one SYNC each). The 8080's internal cycles (DAD's two, the fifth
   state of PUSH, CALL, RST, Rcc, and of XTHL's last write) are extra T-states of the cycle that
   precedes them, as in vm80a: [len] is the number of T-states of the cycle without waits. *)

type src = Pc | Hl | Bc | De | Sp | Wz

let src_code = function Pc -> 0 | Hl -> 1 | Bc -> 2 | De -> 3 | Sp -> 4 | Wz -> 5

(* What happens in the last T-state of a cycle. The byte just read is "data"; "d" and "s" are the
   register fields of the opcode (bits 5..3 and 2..0), "rp" its register pair (bits 5..4). *)
type uop =
  | Nop
  | Wz_lo  (** Z <- data *)
  | Wz_hi  (** W <- data *)
  | Lxi  (** W <- data; rp <- data:Z *)
  | Jump  (** W <- data; PC <- data:Z *)
  | Jump_cc  (** W <- data; PC <- data:Z if the condition holds *)
  | Call_addr  (** W <- data; SP <- SP-1 *)
  | Call_addr_cc  (** W <- data; SP <- SP-1 if the condition holds *)
  | Port  (** W, Z <- data: the port number on both halves of the address *)
  | Mov  (** d <- s *)
  | Load  (** d <- data *)
  | Load_a  (** A <- data *)
  | Lhld_lo  (** L <- data; WZ <- WZ+1 *)
  | Lhld_hi  (** H <- data *)
  | Wz_inc  (** WZ <- WZ+1 *)
  | Xchg
  | Sphl
  | Pchl
  | Alu  (** A, flags <- A op s (the byte just read for M and for an immediate); CMP keeps A *)
  | Incdec  (** d, flags <- d +- 1 *)
  | Incdec_mem  (** data, flags <- data +- 1, for the write that follows *)
  | Incdec_pair  (** rp <- rp +- 1 *)
  | Dad
  | Rotate
  | Daa
  | Cma
  | Stc
  | Cmc
  | Di
  | Ei
  | Sp_dec  (** SP <- SP-1 *)
  | Rst  (** PC <- 8 * d *)
  | Call_jump  (** PC <- WZ *)
  | Pop_wz  (** Z <- data; SP <- SP+1 *)
  | Ret  (** PC <- data:Z; SP <- SP+1 *)
  | Pop_lo  (** low register of rp (the flags for PSW) <- data; SP <- SP+1 *)
  | Pop_hi  (** high register of rp (A for PSW) <- data; SP <- SP+1 *)
  | Xthl_end  (** HL <- WZ *)

let uops =
  [
    Nop;
    Wz_lo;
    Wz_hi;
    Lxi;
    Jump;
    Jump_cc;
    Call_addr;
    Call_addr_cc;
    Port;
    Mov;
    Load;
    Load_a;
    Lhld_lo;
    Lhld_hi;
    Wz_inc;
    Xchg;
    Sphl;
    Pchl;
    Alu;
    Incdec;
    Incdec_mem;
    Incdec_pair;
    Dad;
    Rotate;
    Daa;
    Cma;
    Stc;
    Cmc;
    Di;
    Ei;
    Sp_dec;
    Rst;
    Call_jump;
    Pop_wz;
    Ret;
    Pop_lo;
    Pop_hi;
    Xthl_end;
  ]

let uop_code u =
  let rec go i = function [] -> assert false | x :: l -> if x = u then i else go (i + 1) l in
  go 0 uops

let uop_bits = 6

(* What a write cycle drives. *)
type wsrc = W_none | W_a | W_reg | W_data | W_l | W_h | W_push_hi | W_push_lo | W_pc_hi | W_pc_lo

let wsrcs = [ W_none; W_a; W_reg; W_data; W_l; W_h; W_push_hi; W_push_lo; W_pc_hi; W_pc_lo ]

let wsrc_code w =
  let rec go i = function [] -> assert false | x :: l -> if x = w then i else go (i + 1) l in
  go 0 wsrcs

let wsrc_bits = 4

type cycle = { status : int; len : int; src : src; uop : uop; wsrc : wsrc }

type t = {
  cycles : cycle list;  (** The longest path: a taken Rcc or Ccc. *)
  untaken_end : int option;
      (** Index of the last cycle when the condition of Rcc or Ccc is false. *)
}

let fetch ?(uop = Nop) len = { status = 0xa2; len; src = Pc; uop; wsrc = W_none }
let read ?(uop = Nop) src = { status = 0x82; len = 3; src; uop; wsrc = W_none }
let write ?(uop = Nop) src wsrc = { status = 0x00; len = 3; src; uop; wsrc }
let pop uop = { status = 0x86; len = 3; src = Sp; uop; wsrc = W_none }
let push ?(len = 3) ?(uop = Nop) wsrc = { status = 0x04; len; src = Sp; uop; wsrc }
let halt = { status = 0x8a; len = 3; src = Pc; uop = Nop; wsrc = W_none }
let all c = { cycles = c; untaken_end = None }

(* the two address bytes of an instruction, the second with what the instruction does with them *)
let addr16 uop = [ read ~uop:Wz_lo Pc; read ~uop Pc ]

let plan op =
  let hi = op lsr 6 and r = op land 7 and d = (op lsr 3) land 7 in
  if op = 0x76 then all [ fetch 4; halt ]
  else
    match hi with
    | 1 ->
        all
          (if d = 6 then [ fetch 4; write Hl W_reg ]
           else if r = 6 then [ fetch 4; read ~uop:Load Hl ]
           else [ fetch ~uop:Mov 5 ])
    | 2 -> all (if r = 6 then [ fetch 4; read ~uop:Alu Hl ] else [ fetch ~uop:Alu 4 ])
    | 0 -> (
        match r with
        | 0 -> all [ fetch 4 ]
        | 7 ->
            let uop = match d with 4 -> Daa | 5 -> Cma | 6 -> Stc | 7 -> Cmc | _ -> Rotate in
            all [ fetch ~uop 4 ]
        | 1 -> all (if d land 1 = 0 then fetch 4 :: addr16 Lxi else [ fetch ~uop:Dad 10 ])
        | 2 -> (
            match d with
            | 0 -> all [ fetch 4; write Bc W_a ]
            | 1 -> all [ fetch 4; read ~uop:Load_a Bc ]
            | 2 -> all [ fetch 4; write De W_a ]
            | 3 -> all [ fetch 4; read ~uop:Load_a De ]
            | 4 -> all ((fetch 4 :: addr16 Wz_hi) @ [ write ~uop:Wz_inc Wz W_l; write Wz W_h ])
            | 5 -> all ((fetch 4 :: addr16 Wz_hi) @ [ read ~uop:Lhld_lo Wz; read ~uop:Lhld_hi Wz ])
            | 6 -> all ((fetch 4 :: addr16 Wz_hi) @ [ write Wz W_a ])
            | _ -> all ((fetch 4 :: addr16 Wz_hi) @ [ read ~uop:Load_a Wz ]))
        | 3 -> all [ fetch ~uop:Incdec_pair 5 ]
        | 4 | 5 ->
            all
              (if d = 6 then [ fetch 4; read ~uop:Incdec_mem Hl; write Hl W_data ]
               else [ fetch ~uop:Incdec 5 ])
        | _ ->
            (* MVI: the immediate byte is the data a MVI M writes *)
            all
              (if d = 6 then [ fetch 4; read Pc; write Hl W_data ]
               else [ fetch 4; read ~uop:Load Pc ]))
    | _ -> (
        match r with
        | 0 -> { cycles = [ fetch 5; pop Pop_wz; pop Ret ]; untaken_end = Some 0 }
        | 1 -> (
            match d with
            | 5 -> all [ fetch ~uop:Pchl 5 ]
            | 7 -> all [ fetch ~uop:Sphl 5 ]
            | 1 | 3 -> all [ fetch 4; pop Pop_wz; pop Ret ]
            | _ -> all [ fetch 4; pop Pop_lo; pop Pop_hi ])
        | 2 -> all (fetch 4 :: addr16 Jump_cc)
        | 3 -> (
            let io ?uop status wsrc = { (read ?uop Wz) with status; wsrc } in
            match d with
            | 0 | 1 -> all (fetch 4 :: addr16 Jump)
            | 2 -> all [ fetch 4; read ~uop:Port Pc; io 0x10 W_a ]
            | 3 -> all [ fetch 4; read ~uop:Port Pc; io ~uop:Load_a 0x42 W_none ]
            | 4 ->
                all
                  [
                    fetch 4;
                    pop Pop_wz;
                    pop Wz_hi;
                    push ~uop:Sp_dec W_h;
                    push ~len:5 ~uop:Xthl_end W_l;
                  ]
            | 5 -> all [ fetch ~uop:Xchg 4 ]
            | 6 -> all [ fetch ~uop:Di 4 ]
            | _ -> all [ fetch ~uop:Ei 4 ])
        | 4 ->
            {
              cycles =
                (fetch 5 :: addr16 Call_addr_cc)
                @ [ push ~uop:Sp_dec W_pc_hi; push ~uop:Call_jump W_pc_lo ];
              untaken_end = Some 2;
            }
        | 5 ->
            if d land 1 = 0 then
              all [ fetch ~uop:Sp_dec 5; push ~uop:Sp_dec W_push_hi; push W_push_lo ]
            else
              all
                ((fetch 5 :: addr16 Call_addr)
                @ [ push ~uop:Sp_dec W_pc_hi; push ~uop:Call_jump W_pc_lo ])
        | 6 -> all [ fetch 4; read ~uop:Alu Pc ]
        | _ -> all [ fetch ~uop:Sp_dec 5; push ~uop:Sp_dec W_pc_hi; push ~uop:Rst W_pc_lo ])

let table = Array.init 256 plan
let max_cycles = 5
let cycles op = table.(op land 0xff).cycles

(* Cycle [k] of [op]; past the end, a placeholder that the sequencer never reaches. *)
let cycle op k =
  match List.nth_opt (cycles op) k with
  | Some c -> c
  | None -> { status = 0; len = 3; src = Pc; uop = Nop; wsrc = W_none }

let is_last op k = k = List.length (cycles op) - 1

(* Cycle [k] ends the instruction when its condition is false. *)
let is_untaken_end op k = table.(op land 0xff).untaken_end = Some k
let total l = List.fold_left (fun n c -> n + c.len) 0 l

(* T-states with the condition false and true (equal for unconditional opcodes). *)
let tstates op =
  let p = table.(op land 0xff) in
  let untaken =
    match p.untaken_end with
    | None -> total p.cycles
    | Some k -> total (List.filteri (fun i _ -> i <= k) p.cycles)
  in
  (untaken, total p.cycles)

(* Bytes an opcode takes from the instruction stream: its PC-addressed cycles. *)
let length op = List.length (List.filter (fun c -> c.src = Pc && c.status <> 0x8a) (cycles op))
