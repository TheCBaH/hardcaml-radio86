(* The Intel 8257 DMA controller after its data sheet, a state for each CPU clock enable [tick]: SI is
   idle, S0 waits for HLDA, S1 to S4 transfer a byte, and SW waits from S3 on while READY is low,
   except in a verify cycle. DRQ is sampled on the ticks that end SI, S0 and S4, HLDA on the last two.
   HRQ falls after an S0 that finds no enabled request, and after an S4 that finds none or HLDA gone,
   so a peripheral drops DRQ before S4 ends or gets another cycle. The channel is chosen on entering
   S1, channel 0 first.

   The bus is the controller's from S1 to S4. DACK and the read command are active from S2 to S4, the
   write command from S3, with extended write from S2, and TC from S3 in a cycle whose count is 0.

   At A3 = 0 are the channel registers: A2-A1 the channel, A0 = 0 the address, 1 the terminal count,
   whose bits 15-14 give the cycle (0 verify, 1 peripheral to memory, 2 memory to peripheral). Each
   takes two writes, low byte first, told apart by the first/last flip-flop. At 8 is the mode set
   register, a write of which clears the flip-flop. With auto load a write to channel 2 writes channel
   3 too, and the first channel 2 cycle after its terminal count starts by taking channel 3's
   registers.

   Register reads, with the status register, and the MARK output are not modelled: the RK86 decodes
   writes only and leaves MARK unconnected. Rotating priority and cycle type 3, which verifies here,
   are flagged. *)
open Hardcaml
open Signal

module I = struct
  type 'a t = {
    clock : 'a;
    rst_in : 'a;
    tick : 'a;
    write : 'a;  (** a strobe: a register write commits *)
    a : 'a; [@bits 4]
    wdata : 'a; [@bits 8]
    drq : 'a; [@bits 4]
    hlda : 'a;
    ready : 'a;
  }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t = {
    hrq : 'a;
    aen : 'a;  (** the controller has the bus *)
    addr : 'a; [@bits 16]
    memr : 'a;
    memw : 'a;
    ior : 'a;
    iow : 'a;
    dack : 'a; [@bits 4]
    tc : 'a;
    xfer : 'a;  (** one master clock: the edge that ends S4, and with it the write command *)
    unsupported : 'a;
  }
  [@@deriving hardcaml]
end

(* the states *)
let si = 0
let s0 = 1
let s1 = 2
let s2 = 3
let s3 = 4
let sw = 5
let s4 = 6

(* bits of the mode set register, above the four channel enables *)
let rotating_priority = 4
let extended_write = 5
let tc_stop = 6
let auto_load = 7

let create (i : t I.t) =
  let spec = Reg_spec.create ~clock:i.clock ~clear:i.rst_in () in
  let reg_ w = Always.Variable.reg ~width:w spec in
  let state = reg_ 3 and channel = reg_ 2 and hrq = reg_ 1 in
  let mode = reg_ 8 and last_byte = reg_ 1 and reload = reg_ 1 in
  let address = List.init 4 (fun _ -> reg_ 16) and count = List.init 4 (fun _ -> reg_ 16) in
  let v = Always.Variable.value in
  let in_s n = v state ==:. n in
  let current regs = mux (v channel) (List.map v regs) in
  let addr = current address and terminal_count = current count in
  let kind = terminal_count.:[15, 14] and left = terminal_count.:[13, 0] in
  let to_memory = kind ==:. 1 and from_memory = kind ==:. 2 in
  let verify = ~:(to_memory |: from_memory) in
  let command = in_s s2 |: in_s s3 |: in_s sw |: in_s s4 in
  let late = in_s s3 |: in_s sw |: in_s s4 in
  let writing = late |: (in_s s2 &: (v mode).:(extended_write)) in
  let auto = (v mode).:(auto_load) in
  let tc = late &: (left ==:. 0) in
  let ending = i.tick &: in_s s4 in
  let reloads = tc &: auto &: (v channel ==:. 2) in
  let stops = in_s s4 &: tc &: (v mode).:(tc_stop) &: ~:reloads in
  let stopped = mux2 stops (binary_to_onehot (v channel)) (zero 4) in
  let request = i.drq &: (v mode).:[3, 0] &: ~:stopped in
  let requested = request <>:. 0 in
  let first =
    let c = of_int ~width:2 in
    mux2 request.:(0) (c 0) @@ mux2 request.:(1) (c 1) @@ mux2 request.:(2) (c 2) (c 3)
  in
  let granted = i.tick &: (in_s s0 |: in_s s4) &: i.hlda &: requested in
  let takes_three = granted &: (first ==:. 2) &: (v reload |: (ending &: reloads)) in
  let register_write = i.write &: ~:(i.a.:(3)) in
  let mode_write = i.write &: (i.a ==:. 8) in
  let is_count = i.a.:(0) in
  let merged r = mux2 (v last_byte) (i.wdata @: (v r).:[7, 0]) ((v r).:[15, 8] @: i.wdata) in
  let program k (a, c) =
    let named = i.a.:[2, 1] ==:. k in
    let duplicated = if k = 3 then auto &: (i.a.:[2, 1] ==:. 2) else gnd in
    let selected = register_write &: (named |: duplicated) in
    Always.
      [
        when_ (selected &: ~:is_count) [ a <-- merged a ];
        when_ (selected &: is_count) [ c <-- merged c ];
      ]
  in
  (* a channel's registers past the cycle that ends on this clock; channel 3 may be that one on the
     clock that takes its registers *)
  let moved k =
    let a = v (List.nth address k) and c = v (List.nth count k) in
    let ends = ending &: (v channel ==:. k) in
    (ends, mux2 ends (a +:. 1) a, mux2 ends (c.:[15, 14] @: (c.:[13, 0] -:. 1)) c)
  in
  let advance k (a, c) =
    let ends, a', c' = moved k in
    Always.when_ ends Always.[ a <-- a'; c <-- c' ]
  in
  let take_three =
    let _, a, c = moved 3 in
    Always.[ List.nth address 2 <-- a; List.nth count 2 <-- c; reload <--. 0 ]
  in
  let registers = List.combine address count in
  Always.(
    compile
      ([
         when_ i.tick
           [
             switch (v state)
               [
                 (of_int ~width:3 si, [ when_ requested [ state <--. s0; hrq <--. 1 ] ]);
                 ( of_int ~width:3 s0,
                   [
                     if_ ~:requested
                       [ state <--. si; hrq <--. 0 ]
                       [ when_ i.hlda [ state <--. s1 ] ];
                   ] );
                 (of_int ~width:3 s1, [ state <--. s2 ]);
                 (of_int ~width:3 s2, [ state <--. s3 ]);
                 ( of_int ~width:3 s3,
                   [ if_ (i.ready |: verify) [ state <--. s4 ] [ state <--. sw ] ] );
                 (of_int ~width:3 sw, [ when_ i.ready [ state <--. s4 ] ]);
                 ( of_int ~width:3 s4,
                   [ if_ (i.hlda &: requested) [ state <--. s1 ] [ state <--. si; hrq <--. 0 ] ] );
               ];
           ];
         when_ granted [ channel <-- first ];
         when_ (ending &: stops) [ mode <-- (v mode &: ~:(uresize stopped 8)) ];
       ]
      @ List.mapi advance registers
      @ [ when_ (ending &: reloads) [ reload <--. 1 ]; when_ takes_three take_three ]
      @ List.concat (List.mapi program registers)
      @ [
          when_ register_write [ last_byte <-- ~:(v last_byte) ];
          when_ mode_write
            [ mode <-- i.wdata; last_byte <--. 0; when_ ~:(i.wdata.:(auto_load)) [ reload <--. 0 ] ];
        ]));
  {
    O.hrq = v hrq;
    aen = ~:(in_s si |: in_s s0);
    addr;
    memr = from_memory &: command;
    memw = to_memory &: writing;
    ior = to_memory &: command;
    iow = from_memory &: writing;
    dack = mux2 command (binary_to_onehot (v channel)) (zero 4);
    tc;
    xfer = ending &: ~:verify &: ~:(i.rst_in);
    unsupported =
      mode_write &: i.wdata.:(rotating_priority)
      |: (i.write &: i.a.:(3) &: (i.a.:[2, 0] <>:. 0))
      |: (register_write &: is_count &: v last_byte &: (i.wdata.:[7, 6] ==:. 3));
  }

(** The controller on the RK86's bus, with MEMR and MEMW swapped: memory is read in the cycle the
    controller calls a write, which the monitor programs, and written, with the byte [data] of the
    peripheral, in the one it calls a read. *)
let master (o : _ O.t) ~data =
  {
    Bus.Master.owner_dma = o.aen;
    dma_a = o.addr;
    dma_dout = data;
    dma_read = o.memw;
    dma_write = o.memr;
    dma_xfer = o.xfer;
  }
