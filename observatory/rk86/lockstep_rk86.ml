module Lockstep = I8080_trace.Lockstep
module Instr = I8080_trace.Instr
module Cpu_bus = I8080_trace.Bus
module Frame = I8080_trace.Frame

type counts = {
  shadow_reads : int;
  rom_reads : int;
  ram_reads : int;
  ram_writes : int;
  device_reads : int;
  device_writes : int;
  open_reads : int;
  master_reads : int;
  master_writes : int;
}

type report = {
  lockstep : Lockstep.report;
  epochs : int;
  cut : int;
  counts : counts;
  device_writes : (int * int) list;
  ram_differs : (int * int * int option) option;
}

let known =
  [
    (0xe3, "access order", "XTHL writes SP+1 before SP on the 8080; Rivet's model writes SP first");
  ]

let no_counts =
  {
    shadow_reads = 0;
    rom_reads = 0;
    ram_reads = 0;
    ram_writes = 0;
    device_reads = 0;
    device_writes = 0;
    open_reads = 0;
    master_reads = 0;
    master_writes = 0;
  }

let count (c : counts) (x : Rk_mem.transfer) =
  match (x.region, x.write) with
  | Shadow, _ -> { c with shadow_reads = c.shadow_reads + 1 }
  | Rom, _ -> { c with rom_reads = c.rom_reads + 1 }
  | Ram, false -> { c with ram_reads = c.ram_reads + 1 }
  | Ram, true -> { c with ram_writes = c.ram_writes + 1 }
  | Device, false -> { c with device_reads = c.device_reads + 1 }
  | Device, true -> { c with device_writes = c.device_writes + 1 }
  | Open, _ -> { c with open_reads = c.open_reads + 1 }

let name (region : Rk_mem.region) write =
  match region with
  | Shadow -> "shadow read"
  | Rom -> "rom read"
  | Ram -> if write then "ram write" else "ram read"
  | Device -> if write then "device write" else "device read"
  | Open -> "open read"

let show write addr data =
  Printf.sprintf "%s %04x=%02x" (if write then "write" else "read") addr data

(* each transfer of the model has its record and each record its transfer, in any order: the pins'
   comparison has the order. The writes above the RAM are held to theirs. *)
let matched mem (model : Rk_mem.transfer list) (records : Commits.commit list) =
  let fields (c : Commits.commit) =
    match (c.write, c.addr, c.data) with Some w, Some a, Some d -> Some (w, a, d) | _ -> None
  in
  let rec take write addr = function
    | [] -> None
    | (w, a, d) :: rest when w = write && a = addr -> Some (d, rest)
    | r :: rest -> Option.map (fun (d, l) -> (d, r :: l)) (take write addr rest)
  in
  let rec pair left = function
    | (x : Rk_mem.transfer) :: more -> (
        let made = show x.write x.addr x.data in
        match take x.write x.addr left with
        | None -> Error (name x.region x.write, "no record of the model's " ^ made)
        | Some (d, _) when d <> x.data ->
            Error (name x.region x.write, Printf.sprintf "recorded %02x, model %s" d made)
        | Some (_, left) -> pair left more)
    | [] -> (
        match left with
        | [] -> Ok ()
        | (w, a, d) :: _ ->
            Error
              ( name (Rk_mem.region mem ~write:w a) w,
                "a record the model did not make: " ^ show w a d ))
  in
  if List.exists (fun c -> fields c = None) records then
    Error ("commit", "a field of a record is unknown")
  else
    let records = List.filter_map fields records in
    Result.bind (pair records model) (fun () ->
        let above writes = List.filter (fun (a, _) -> a >= Rk_mem.ram_size) writes in
        let observed = List.filter_map (fun (w, a, d) -> if w then Some (a, d) else None) records
        and made =
          List.filter_map
            (fun (x : Rk_mem.transfer) -> if x.write then Some (x.addr, x.data) else None)
            model
        in
        if above observed = above made then Ok ()
        else
          let list l = String.concat "; " (List.map (fun (a, d) -> show true a d) (above l)) in
          Error
            ( "device write order",
              Printf.sprintf "recorded [%s], model [%s]" (list observed) (list made) ))

(* The model's memory, fed from the stream of records and RESETs as the instructions run. *)
module Memory = struct
  type value = int

  type t = {
    mem : Rk_mem.t;
    cycle_of : int -> int;  (** the master cycle of a T-state *)
    mutable stream : Commits.out list;  (** not yet taken *)
    mutable window : Commits.out list;  (** taken up to the end of the instruction, not applied *)
    mutable records : Commits.commit list;  (** the CPU's, of the instruction *)
    mutable first : bool;  (** no instruction of the epoch has run *)
    mutable fault : (string * string) option;
    mutable counts : counts;
    mutable image : Commits.Mem_fold.t;  (** the baseline under the records taken *)
  }

  let fault t what detail = if t.fault = None then t.fault <- Some (what, detail)

  (* a record that no transfer of the model stands for changes its memory as it is *)
  let replay t ~check (c : Commits.commit) =
    match (c.write, c.addr, c.data) with
    | Some true, Some a, Some d -> Rk_mem.master_write t.mem a d
    | Some false, Some a, Some d -> (
        match Rk_mem.master_read t.mem a with
        | Some m when check && m <> d ->
            fault t "master read" (Printf.sprintf "recorded %02x, model %s" d (show false a m))
        | _ -> ())
    | _ -> fault t "commit" "a field of a record is unknown"

  let apply t = function
    | Commits.Reset _ -> Rk_mem.reset t.mem
    | Commit ({ owner = Some Dma; write; _ } as c) ->
        replay t ~check:true c;
        let n = t.counts in
        t.counts <-
          (if write = Some true then { n with master_writes = n.master_writes + 1 }
           else { n with master_reads = n.master_reads + 1 })
    | Commit ({ owner = Some Cpu; _ } as c) -> replay t ~check:false c
    | Commit { owner = None; _ } -> fault t "commit" "the owner of a record is unknown"
    | Discarded _ | Note _ -> ()

  let upto t last =
    let rec go taken = function
      | o :: rest when Commits.cycle o <= last ->
          t.image <- Commits.Mem_fold.step t.image o;
          go (o :: taken) rest
      | rest ->
          t.stream <- rest;
          List.rev taken
    in
    go [] t.stream

  let cpu_record = function Commits.Commit ({ owner = Some Cpu; _ } as c) -> Some c | _ -> None

  let start t (i : Instr.t) =
    t.fault <- None;
    (* nothing of the instruction's own is recorded before its second T-state. What is left from
       before the first of an epoch are the records of skipped and cut instructions. *)
    List.iter
      (fun o ->
        Option.iter
          (fun (c : Commits.commit) ->
            if not t.first then
              fault t "commit"
                (Printf.sprintf "the CPU's record at master cycle %d belongs to no instruction"
                   c.cycle))
          (cpu_record o);
        apply t o)
      (upto t (t.cycle_of i.first));
    t.first <- false;
    t.window <- upto t (t.cycle_of i.last);
    t.records <- List.filter_map cpu_record t.window;
    ignore (Rk_mem.take t.mem : Rk_mem.transfer list);
    List.iter
      (fun (c : Commits.commit) ->
        match (c.write, c.addr, c.data) with
        | Some false, Some a, Some d when Rk_mem.region t.mem ~write:false a = Device ->
            Rk_mem.offer t.mem ~addr:a d
        | _ -> ())
      t.records

  (* applies what comes before the CPU's next record, the one of the transfer being made *)
  let rec advance t =
    match t.window with
    | [] -> ()
    | o :: rest ->
        t.window <- rest;
        if cpu_record o = None then begin
          apply t o;
          advance t
        end

  let load8 t addr =
    advance t;
    Rk_mem.load8 t.mem addr

  let store8 t addr v =
    advance t;
    ignore (Rk_mem.store8 t.mem addr v : Rk_mem.t);
    t

  (* IN and OUT of port pp reach pp:pp through the same decode *)
  let input t port = load8 t (port * 0x101)
  let output t port v = ignore (store8 t (port * 0x101) v : t)
  let poke t addr s = Rk_mem.poke t.mem addr s

  let verdict t =
    List.iter (fun o -> if cpu_record o = None then apply t o) t.window;
    t.window <- [];
    let model = Rk_mem.take t.mem in
    match t.fault with
    | Some f -> Error f
    | None ->
        Result.map
          (fun () -> t.counts <- List.fold_left count t.counts model)
          (matched t.mem model t.records)
end

module Model = Lockstep.Make (Memory)

(* The T-states an instruction stood in HOLD. Its machine cycles take three T-states besides their
   waits, XTHL's second write five, and the fetch what is left of the model's count. HOLD is taken
   before T3: HLDA is high from T3 of a read and from the T-state after a write's T3, and what a
   cycle runs beyond its length is HOLD, with HLDA high through it. An instruction with a cycle that
   does not fit holds nothing, so its T-state count differs. *)
let held ~hlda (i : Instr.t) ~model =
  match i.accesses with
  | [] -> 0
  | fetch :: others ->
      let xthl = List.nth_opt i.bytes 0 = Some 0xe3 and n = List.length others in
      let others = List.mapi (fun k c -> (c, if xthl && k = n - 1 then 5 else 3)) others in
      let fetch = (fetch, model - List.fold_left (fun a (_, length) -> a + length) 0 others) in
      let rec go total = function
        | [] -> total
        | ((c : Cpu_bus.cycle), length) :: rest -> (
            let stop =
              match rest with ((next : Cpu_bus.cycle), _) :: _ -> next.first | [] -> i.last + 1
            in
            let over = stop - c.first - c.waits - length in
            let high =
              List.length
                (List.filter Fun.id (List.init (stop - c.first) (fun k -> hlda (c.first + k))))
            in
            let before_hlda =
              match c.kind with
              | Fetch | Mem_read | Stack_read | Io_read | Int_ack -> Some 2
              | Mem_write | Stack_write | Io_write -> Some 3
              | Halt_ack | Other -> None
            in
            match before_hlda with
            | Some b when (over = 0 && high <= length - b) || (over > 0 && high = length - b + over)
              ->
                go (total + over) rest
            | _ -> 0)
      in
      go 0 (fetch :: others)

(* the instructions by RESET epoch *)
let by_epoch instrs =
  List.fold_right
    (fun (i : Instr.t) -> function
      | ((j : Instr.t) :: _ as epoch) :: rest when j.epoch = i.epoch -> (i :: epoch) :: rest
      | groups -> [ i ] :: groups)
    instrs []

(* an epoch without the instructions at its end that a RESET cut short, and their number *)
let uncut epoch =
  let rec drop n = function
    | (i : Instr.t) :: rest when (not i.complete) && String.starts_with ~prefix:"reset" i.why ->
        drop (n + 1) rest
    | l -> (List.rev l, n)
  in
  drop 0 (List.rev epoch)

let joined (a : Lockstep.report) (b : Lockstep.report) =
  {
    Lockstep.compared = a.compared + b.compared;
    skipped = a.skipped + b.skipped;
    partial = a.partial + b.partial;
    tail = a.tail + b.tail;
    halted = b.halted;
    divergence = (if a.divergence = None then b.divergence else a.divergence);
    model_tstates = a.model_tstates + b.model_tstates;
    waits = a.waits + b.waits;
    held = a.held + b.held;
    all = a.all @ b.all;
    classified = a.classified @ b.classified;
  }

let run ?plant ?(all = false) ~rom ?(ram = "") (capture : Observe.capture) =
  let frames = Array.of_list capture.frames in
  let cycle_of n = fst frames.(n) in
  let time_of n = if n < Array.length frames then Some (snd frames.(n)).Frame.time else None in
  let hlda n = (snd frames.(n)).Frame.hlda = Some true in
  let mem = Rk_mem.create ~rom ~ram () in
  let baseline = ram ^ String.make (Rk_mem.ram_size - String.length ram) '\000' in
  let memory =
    {
      Memory.mem;
      cycle_of;
      stream =
        List.filter_map
          (function Events.Bus ((Commits.Commit _ | Reset _) as o) -> Some o | _ -> None)
          capture.events;
      window = [];
      records = [];
      first = true;
      fault = None;
      counts = no_counts;
      image = Commits.Mem_fold.create ~size:Rk_mem.ram_size ~baseline ();
    }
  in
  let instrs =
    List.filter_map
      (function
        | Events.Cpu { ev = I8080_trace.Events.Instr (Instr.Instruction i); _ } -> Some i
        | _ -> None)
      capture.events
  in
  let epochs = List.map uncut (by_epoch instrs) in
  let cut = List.fold_left (fun a (_, n) -> a + n) 0 epochs in
  let epochs = List.filter (( <> ) []) (List.map fst epochs) in
  let setup = { Lockstep.memory = []; pc = 0; sp = 0; known; start_regs = None } in
  let model epoch =
    memory.first <- true;
    Model.run ?plant ~all ~held:(held ~hlda) memory setup ~time_of epoch
  in
  let rec go ran (r : Lockstep.report) = function
    | epoch :: rest when all || r.divergence = None -> go (ran + 1) (joined r (model epoch)) rest
    | _ -> (ran, r)
  in
  let ran, lockstep = match epochs with [] -> (0, model []) | e :: rest -> go 1 (model e) rest in
  let rec differs a =
    if a = Rk_mem.ram_size then None
    else
      let m = Rk_mem.ram_byte mem a and o = Commits.Mem_fold.byte memory.image a in
      if o = Some m then differs (a + 1) else Some (a, m, o)
  in
  {
    lockstep;
    epochs = ran;
    cut;
    counts = memory.counts;
    device_writes = Rk_mem.device_writes mem;
    ram_differs = differs 0;
  }
