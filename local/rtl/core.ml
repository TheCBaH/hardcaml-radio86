(* The Intel 8080 in Hardcaml: all 256 opcodes, with I/O, HOLD/HLDA and INT/INTA.

   One enabled clock cycle is one T-state (K2). The pins are a function of the state registers only
   (Moore), so the values seen in the cycle that ends T-state k are the pins of T-state k together with
   the inputs applied during it: this is the sample of the K4 pin trace.

   Sequencing: an instruction is a list of bus-visible machine cycles ({!Plan}); a ROM indexed by the
   opcode and the cycle number gives each cycle's status word, length, address source, micro-operation
   and write source; beyond that, only the opcode's register and condition fields are decoded here. The
   T-states past T3 of a cycle are the internal work the 8080 does after the bus transfer. All register
   effects of a cycle happen in its last T-state, and the address of the next cycle is formed in its T1
   from the registers that effect has just written. *)
open Hardcaml
open Signal
module A = Alu.Make (Signal)

module I = struct
  type 'a t = {
    clock : 'a;
    tick : 'a;  (** T-state enable: the CPU advances only in cycles where it is high *)
    rst_in : 'a;  (** the RESET pin (K4 [reset]); named so that Vcd.wrap does not drop it *)
    ready : 'a;
    hold : 'a;
    int_req : 'a;
    di : 'a; [@bits 8]
  }
  [@@deriving hardcaml]
end

module Pins = struct
  type 'a t = {
    a : 'a; [@bits 16]
    dout : 'a; [@bits 8]
    dout_en : 'a;  (** [dout] is driven: the status word in T1, the data of a write from T2 *)
    sync : 'a;
    dbin : 'a;
    wr_n : 'a;
    wait_ : 'a;
    hlda : 'a;
    inte : 'a;
  }
  [@@deriving hardcaml]
end

(* what a waveform shows besides the pins: the strobe that ends a T-state, the registers, the sequencer *)
module Debug = struct
  type 'a t = {
    sample : 'a;  (** the sample strobe: high in the cycle that ends a T-state *)
    acc : 'a; [@bits 8]
    bc : 'a; [@bits 16]
    de : 'a; [@bits 16]
    hl : 'a; [@bits 16]
    sp : 'a; [@bits 16]
    pc : 'a; [@bits 16]
    wz : 'a; [@bits 16]
    z : 'a;
    s : 'a;
    p : 'a;
    c : 'a;
    ac : 'a;
    tstate : 'a; [@bits 3]
    cycle : 'a; [@bits 3]
    accept : 'a;  (** a bus transfer is accepted in this T-state (T3, or the first TWH) *)
    opcode : 'a; [@bits 8]  (** the last opcode accepted *)
  }
  [@@deriving hardcaml]
end

(* the port names are the fields' own: [pins] and [debug] add no prefix *)
module O = struct
  type 'a t = { pins : 'a Pins.t; debug : 'a Debug.t } [@@deriving hardcaml]
end

(* T-state register; [t4] stands for every T-state after T3 of a cycle *)
let idle = 0
let t1 = 1
let t2 = 2
let tw = 3
let t3 = 4
let t4 = 5
let twh = 6
let thold = 7

let create (i : _ I.t) =
  (* RESET is the synchronous clear of every register: it does not wait for [tick] *)
  let spec = Reg_spec.create ~clock:i.clock ~clear:i.rst_in () in
  let reg w = Always.Variable.reg ~enable:i.tick ~width:w spec in
  let t = reg 3 and cyc = reg 3 and xc = reg 4 and addr = reg 16 in
  let pc = reg 16 and sp = reg 16 and wz = reg 16 in
  let ir = reg 8 and dlat = reg 8 in
  let ra = reg 8 and rb = reg 8 and rc = reg 8 and rd = reg 8 and re = reg 8 in
  let rh = reg 8 and rl = reg 8 in
  let fs = reg 1 and fz = reg 1 and fac = reg 1 and fp = reg 1 and fc = reg 1 in
  let inte = reg 1 and first_twh = reg 1 in
  let hlda = reg 1 and hacc = reg 1 and iack = reg 1 and from_halt = reg 1 and hexit = reg 2 in
  let v = Always.Variable.value in
  let in_t n = v t ==:. n in
  let irv = v ir and cycv = v cyc in
  (* the sequencing ROM, one row per cycle number. A row whose 256 entries are equal is a constant: the
     fetch row's status and source, which T1 and T2 of cycle 0 use while [ir] still holds the previous
     opcode. *)
  let rom ~width field =
    mux cycv
      (List.init Plan.max_cycles (fun k ->
           match List.init 256 (fun op -> field (Plan.cycle op k)) with
           | x :: rest when List.for_all (( = ) x) rest -> of_int ~width x
           | row -> mux irv (List.map (of_int ~width) row)))
  in
  let rom_status = rom ~width:8 (fun c -> c.Plan.status) in
  let len = rom ~width:4 (fun c -> c.Plan.len) in
  let src = rom ~width:3 (fun c -> Plan.src_code c.src) in
  let uop = rom ~width:Plan.uop_bits (fun c -> Plan.uop_code c.uop) in
  let wsrc = rom ~width:Plan.wsrc_bits (fun c -> Plan.wsrc_code c.wsrc) in
  let cyc_rom field =
    mux cycv
      (List.init Plan.max_cycles (fun k ->
           mux irv (List.init 256 (fun op -> if field op k then vdd else gnd))))
  in
  let last = cyc_rom Plan.is_last and cond_end = cyc_rom Plan.is_untaken_end in
  (* an instruction that INTA supplies: its fetch is the acknowledge cycle (23, or 2b out of a halt), its
     other bytes come with 03, and PC does not move *)
  let status =
    let c = of_int ~width:8 in
    mux2
      (v iack &: (cycv ==:. 0))
      (mux2 (v from_halt) (c 0x2b) (c 0x23))
      (mux2 (v iack &: (rom_status ==:. 0x82) &: (src ==:. 0)) (c 0x03) rom_status)
  in
  (* the opcode's operand fields. [&:], [|:], [==:] and the aliases [&&:], [||:] below share one
     precedence level and associate to the left, so every mix of and and or is bracketed *)
  let r3 = irv.:[2, 0] and d3 = irv.:[5, 3] and rp = irv.:[5, 4] in
  let odd_d = d3.:[0, 0] in
  let ( &&: ) = ( &: ) and ( ||: ) = ( |: ) in
  let uop_is u = uop ==:. Plan.uop_code u in
  (* register file; selector 6 is memory, which reads as the byte just fetched *)
  let get8 sel = mux sel [ v rb; v rc; v rd; v re; v rh; v rl; v dlat; v ra ] in
  let set8 sel value =
    List.concat_map
      (fun (n, r) -> Always.[ when_ (sel ==:. n) [ r <-- value ] ])
      [ (0, rb); (1, rc); (2, rd); (3, re); (4, rh); (5, rl); (6, dlat); (7, ra) ]
  in
  let bc = v rb @: v rc and de = v rd @: v re and hl = v rh @: v rl in
  let get_pair sel = mux sel [ bc; de; hl; v sp ] in
  let set_pair sel value =
    let hi = value.:[15, 8] and lo = value.:[7, 0] in
    Always.
      [
        when_ (sel ==:. 0) [ rb <-- hi; rc <-- lo ];
        when_ (sel ==:. 1) [ rd <-- hi; re <-- lo ];
        when_ (sel ==:. 2) [ rh <-- hi; rl <-- lo ];
        when_ (sel ==:. 3) [ sp <-- value ];
      ]
  in
  let f = { A.s = v fs; z = v fz; ac = v fac; p = v fp; c = v fc } in
  let set_flags (n : A.flags) =
    Always.[ fs <-- n.s; fz <-- n.z; fac <-- n.ac; fp <-- n.p; fc <-- n.c ]
  in
  let cond = mux d3 [ ~:(f.z); f.z; ~:(f.c); f.c; ~:(f.p); f.p; ~:(f.s); f.s ] in
  (* the arithmetic ({!Alu}); operand 6 is the byte just read, an immediate included *)
  let a = v ra in
  let alu_res, alu_f = A.alu ~op:d3 ~a ~y:(get8 r3) ~c:f.c in
  let incdec_res, incdec_f = A.incdec ~dec:r3.:[0, 0] ~x:(get8 d3) ~c:f.c in
  let rot_res, rot_c = A.rotate ~op:d3.:[1, 0] ~a ~c:f.c in
  let daa_res, daa_f = A.daa ~a ~ac:f.ac ~c:f.c in
  let dad17 = uresize hl 17 +: uresize (get_pair rp) 17 in
  (* what a write cycle puts on the data bus *)
  let wdata =
    let table =
      [
        (Plan.W_none, zero 8);
        (Plan.W_a, a);
        (Plan.W_reg, get8 r3);
        (Plan.W_data, v dlat);
        (Plan.W_l, v rl);
        (Plan.W_h, v rh);
        (Plan.W_push_hi, mux rp [ v rb; v rd; v rh; v ra ]);
        (Plan.W_push_lo, mux rp [ v rc; v re; v rl; A.pack f ]);
        (Plan.W_pc_hi, (v pc).:[15, 8]);
        (Plan.W_pc_lo, (v pc).:[7, 0]);
      ]
    in
    mux wsrc (List.map (fun w -> List.assoc w table) Plan.wsrcs)
  in
  (* the cycle in progress *)
  let halt_cycle = status ==:. 0x8a in
  let rd_like = status.:[1, 1] &&: ~:halt_cycle in
  let wr_like = ~:(status.:[1, 1]) in
  let src_sel = mux2 (cycv ==:. 0) (zero 3) src in
  let a_now = mux src_sel [ v pc; hl; bc; de; v sp; v wz ] in
  let finished = last ||: (cond_end &&: ~:cond) in
  let fin = in_t t3 &&: (len ==:. 3) ||: (in_t t4 &&: (v xc ==:. 0)) in
  (* HOLD is taken in T2 (or the last Tw) of a cycle: HLDA rises with T3 of a read and after T3 of a
     write, the cycle runs to its end and the core then idles in [thold] until HOLD falls. HLDA follows
     a HOLD that falls earlier, and the core goes on. *)
  let hold_track =
    Always.[ when_ (v hacc) [ hlda <-- i.hold; when_ ~:(i.hold) [ hacc <--. 0 ] ] ]
  in
  (* INT is sampled in the last T-state of an instruction, not after EI or DI and not while a HOLD is
     being acknowledged *)
  let int_take = i.int_req &&: v inte &&: ~:(uop_is Plan.Ei ||: uop_is Plan.Di) &&: ~:(v hacc) in
  let advance =
    Always.
      [
        when_ fin
          [
            if_ (v hacc &&: i.hold) [ t <--. thold ] [ t <--. t1 ];
            if_ finished
              [ cyc <--. 0; iack <-- int_take; from_halt <--. 0; when_ int_take [ inte <--. 0 ] ]
              [ cyc <-- cycv +:. 1 ];
          ];
      ]
  in
  (* halted: HLDA follows HOLD; an INT with INTE set ends the halt two T-states later with an
     acknowledge cycle. A HOLD being granted holds that exit back, and INT is sampled again when it
     falls. *)
  let halted =
    Always.
      [
        hlda <-- i.hold;
        if_ i.hold
          [ hexit <--. 0 ]
          [
            if_
              (v hexit ==:. 0)
              [ when_ (i.int_req &&: v inte) [ hexit <--. 1 ] ]
              [
                if_
                  (v hexit ==:. 1)
                  [ hexit <--. 2 ]
                  [
                    hexit <--. 0; t <--. t1; cyc <--. 0; iack <--. 1; from_halt <--. 1; inte <--. 0;
                  ];
              ];
          ];
      ]
  in
  (* T2 and each Tw: READY decides between T3 and one more wait; the halt cycle ignores it *)
  let wait_state =
    Always.
      [
        if_ halt_cycle
          ([ t <--. twh; first_twh <--. 1 ] @ halted)
          [
            if_ i.ready
              [
                t <--. t3;
                when_ rd_like [ dlat <-- i.di ];
                when_ (cycv ==:. 0) [ ir <-- i.di ];
                when_ i.hold [ hacc <--. 1; when_ rd_like [ hlda <--. 1 ] ];
              ]
              [ t <--. tw ];
          ];
      ]
  in
  let t3_state = Always.[ when_ (len <>:. 3) [ t <--. t4; xc <-- len -:. 4 ]; proc hold_track ] in
  let t4_state = Always.[ when_ (v xc <>:. 0) [ xc <-- v xc -:. 1 ]; proc hold_track ] in
  (* the micro-operation of the cycle, in its last T-state ({!Plan.uop}) *)
  let data_z = v dlat @: (v wz).:[7, 0] in
  let wz_lo = Always.[ wz <-- (v wz).:[15, 8] @: v dlat ] in
  let wz_hi = Always.[ wz <-- data_z ] in
  let sp_inc = Always.[ sp <-- v sp +:. 1 ] and sp_dec = Always.[ sp <-- v sp -:. 1 ] in
  let pop_to ~hi =
    Always.
      [
        when_ (rp ==:. 0) [ (if hi then rb else rc) <-- v dlat ];
        when_ (rp ==:. 1) [ (if hi then rd else re) <-- v dlat ];
        when_ (rp ==:. 2) [ (if hi then rh else rl) <-- v dlat ];
        when_ (rp ==:. 3) (if hi then [ ra <-- v dlat ] else set_flags (A.unpack (v dlat)));
      ]
  in
  let uop_effect (u : Plan.uop) =
    let open Always in
    let open Plan in
    match u with
    | Nop -> []
    | Wz_lo -> wz_lo
    | Wz_hi -> wz_hi
    | Lxi -> wz_hi @ set_pair rp data_z
    | Jump -> wz_hi @ [ pc <-- data_z ]
    | Jump_cc -> wz_hi @ [ when_ cond [ pc <-- data_z ] ]
    | Call_addr -> wz_hi @ sp_dec
    | Call_addr_cc -> wz_hi @ [ when_ cond sp_dec ]
    | Port -> [ wz <-- v dlat @: v dlat ]
    | Mov -> set8 d3 (get8 r3)
    | Load -> set8 d3 (v dlat)
    | Load_a -> [ ra <-- v dlat ]
    | Lhld_lo -> [ rl <-- v dlat; wz <-- v wz +:. 1 ]
    | Lhld_hi -> [ rh <-- v dlat ]
    | Wz_inc -> [ wz <-- v wz +:. 1 ]
    | Xchg -> [ rd <-- v rh; re <-- v rl; rh <-- v rd; rl <-- v re ]
    | Sphl -> [ sp <-- hl ]
    | Pchl -> [ pc <-- hl ]
    | Alu -> set_flags alu_f @ [ when_ (d3 <>:. 7) [ ra <-- alu_res ] ]
    | Incdec | Incdec_mem -> set_flags incdec_f @ set8 d3 incdec_res
    | Incdec_pair -> set_pair rp (mux2 odd_d (get_pair rp -:. 1) (get_pair rp +:. 1))
    | Dad -> [ rh <-- dad17.:[15, 8]; rl <-- dad17.:[7, 0]; fc <-- dad17.:(16) ]
    | Rotate -> [ ra <-- rot_res; fc <-- rot_c ]
    | Daa -> (ra <-- daa_res) :: set_flags daa_f
    | Cma -> [ ra <-- ~:a ]
    | Stc -> [ fc <--. 1 ]
    | Cmc -> [ fc <-- ~:(f.c) ]
    | Di -> [ inte <--. 0 ]
    | Ei -> [ inte <--. 1 ]
    | Sp_dec -> sp_dec
    | Rst -> [ pc <-- zero 10 @: d3 @: zero 3 ]
    | Call_jump -> [ pc <-- v wz ]
    | Pop_wz -> wz_lo @ sp_inc
    | Ret -> (pc <-- data_z) :: sp_inc
    | Pop_lo -> sp_inc @ pop_to ~hi:false
    | Pop_hi -> sp_inc @ pop_to ~hi:true
    | Xthl_end -> [ rh <-- (v wz).:[15, 8]; rl <-- (v wz).:[7, 0] ]
  in
  let effects = List.map (fun u -> Always.when_ (fin &&: uop_is u) (uop_effect u)) Plan.uops in
  Always.(
    compile
      [
        switch (v t)
          [
            (of_int ~width:3 idle, [ t <--. t1; cyc <--. 0 ]);
            ( of_int ~width:3 t1,
              [
                t <--. t2;
                addr <-- a_now;
                when_ (rd_like &: (src_sel ==:. 0) &: ~:(v iack)) [ pc <-- v pc +:. 1 ];
              ] );
            (of_int ~width:3 t2, wait_state);
            (of_int ~width:3 tw, wait_state);
            (of_int ~width:3 t3, t3_state);
            (of_int ~width:3 t4, t4_state);
            (of_int ~width:3 twh, (first_twh <--. 0) :: halted);
            (of_int ~width:3 thold, [ when_ ~:(i.hold) [ t <--. t1; hlda <--. 0; hacc <--. 0 ] ]);
          ];
        proc advance;
        proc effects;
      ]);
  let sync = in_t t1 in
  let writing = wr_like &&: (in_t t2 ||: in_t tw ||: in_t t3) in
  let pins =
    {
      Pins.a = mux2 sync a_now (v addr);
      dout = mux2 sync status wdata;
      dout_en = sync ||: writing;
      sync;
      dbin = rd_like &&: (in_t t2 ||: in_t tw);
      wr_n = ~:(wr_like &&: (in_t tw ||: in_t t3));
      wait_ = in_t tw ||: in_t twh;
      hlda = v hlda;
      inte = v inte;
    }
  in
  let debug =
    {
      Debug.sample = i.tick;
      acc = v ra;
      bc;
      de;
      hl;
      sp = v sp;
      pc = v pc;
      wz = v wz;
      z = f.z;
      s = f.s;
      p = f.p;
      c = f.c;
      ac = f.ac;
      tstate = v t;
      cycle = v cyc;
      accept = in_t t3 ||: (in_t twh &&: (v first_twh ==:. 1));
      opcode = v ir;
    }
  in
  { O.pins; debug }
