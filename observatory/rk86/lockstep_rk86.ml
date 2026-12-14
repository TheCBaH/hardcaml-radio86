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

(* The events as they are pulled, the CPU's instructions and the bus records of the machine apart,
   each in order. What has been pulled and not yet taken is what waits in the queues. *)
type source = {
  mutable events : Events.t Seq.t;
  mutable ended : bool;
  instrs : Instr.t Queue.t;
  commits : Commits.out Queue.t;
}

let source events = { events; ended = false; instrs = Queue.create (); commits = Queue.create () }

let pull s =
  (not s.ended)
  &&
  match s.events () with
  | Seq.Nil ->
      s.ended <- true;
      false
  | Cons (e, rest) ->
      s.events <- rest;
      (match e with
      | Events.Bus ((Commits.Commit _ | Reset _) as o) -> Queue.add o s.commits
      | Cpu { ev = I8080_trace.Events.Instr (Instr.Instruction i); _ } -> Queue.add i s.instrs
      | _ -> ());
      true

let next_commit s =
  while Queue.is_empty s.commits && pull s do
    ()
  done;
  Queue.peek_opt s.commits

let next_instr s =
  while Queue.is_empty s.instrs && pull s do
    ()
  done;
  Queue.peek_opt s.instrs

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
    cycle_of : Rk86_clock.t -> Rk86_clock.t;  (** the master cycle of a T-state *)
    release : Rk86_clock.t -> unit;  (** the T-states before this one are not asked for again *)
    src : source;  (** the records not yet taken *)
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
    let rec go taken =
      match next_commit t.src with
      | Some o when Rk86_clock.O.(Commits.cycle o <= last) ->
          ignore (Queue.take t.src.commits : Commits.out);
          t.image <- Commits.Mem_fold.step t.image o;
          go (o :: taken)
      | _ -> List.rev taken
    in
    go []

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
                (Printf.sprintf "the CPU's record at master cycle %s belongs to no instruction"
                   (Rk86_clock.to_string c.cycle)))
          (cpu_record o);
        apply t o)
      (upto t (t.cycle_of i.first));
    t.first <- false;
    t.release i.first;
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
              match rest with
              | ((next : Cpu_bus.cycle), _) :: _ -> next.first
              | [] -> Rk86_clock.add_int i.last 1
            in
            let span = Rk86_clock.diff stop c.first in
            let over = span - c.waits - length in
            let high =
              List.length
                (List.filter Fun.id (List.init span (fun k -> hlda (Rk86_clock.add_int c.first k))))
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

type frames = {
  cycle : Rk86_clock.t -> Rk86_clock.t;  (** the master cycle of a T-state *)
  hlda : Rk86_clock.t -> bool;
  time : Rk86_clock.t -> int64 option;  (** the waveform time of a T-state *)
  release : Rk86_clock.t -> unit;  (** the T-states before this one are not asked for again *)
}

let run_events ?plant ?(all = false) ~rom ?(ram = "") ~frames events =
  let src = source events in
  let mem = Rk_mem.create ~rom ~ram () in
  let baseline = ram ^ String.make (Rk_mem.ram_size - String.length ram) '\000' in
  let memory =
    {
      Memory.mem;
      cycle_of = frames.cycle;
      release = frames.release;
      src;
      window = [];
      records = [];
      first = true;
      fault = None;
      counts = no_counts;
      image = Commits.Mem_fold.create ~size:Rk_mem.ram_size ~baseline ();
    }
  in
  let cut = ref 0 in
  let cut_short (i : Instr.t) = (not i.complete) && String.starts_with ~prefix:"reset" i.why in
  (* The instructions of the next RESET epoch, without those at its end that a RESET cut short, which
     are counted. The sequence goes on from where it was left. *)
  let epoch () =
    Option.map
      (fun (first : Instr.t) ->
        let held = Queue.create () and pending = Queue.create () in
        let rec next () =
          match Queue.take_opt held with
          | Some i -> Seq.Cons (i, next)
          | None -> (
              match next_instr src with
              | Some i when i.epoch = first.epoch ->
                  ignore (Queue.take src.instrs : Instr.t);
                  if cut_short i then Queue.add i pending
                  else begin
                    Queue.transfer pending held;
                    Queue.add i held
                  end;
                  next ()
              | _ ->
                  cut := !cut + Queue.length pending;
                  Queue.clear pending;
                  Seq.Nil)
        in
        next)
      (next_instr src)
  in
  (* the next epoch that has an instruction left, and that instruction's node *)
  let rec nonempty () =
    match epoch () with
    | None -> None
    | Some next -> ( match next () with Seq.Nil -> nonempty () | node -> Some (next, node))
  in
  let setup = { Lockstep.memory = []; pc = 0; sp = 0; known; start_regs = None } in
  let model (next, node) =
    memory.first <- true;
    let r =
      Model.run_seq ?plant ~all ~held:(held ~hlda:frames.hlda) memory setup ~time_of:frames.time
        (fun () -> node)
    in
    (* what a run that stopped leaves of its epoch *)
    Seq.iter (fun _ -> Queue.clear src.commits) next;
    r
  in
  let rec go ran (r : Lockstep.report) =
    match if all || r.divergence = None then nonempty () else None with
    | Some e -> go (ran + 1) (joined r (model e))
    | None -> (ran, r)
  in
  let ran, lockstep =
    match nonempty () with
    | None -> (0, Model.run_seq ?plant ~all memory setup ~time_of:frames.time Seq.empty)
    | Some e -> go 1 (model e)
  in
  (* the cuts of the epochs not run *)
  let rec rest () =
    match epoch () with
    | None -> ()
    | Some next ->
        Seq.iter (fun _ -> Queue.clear src.commits) next;
        rest ()
  in
  rest ();
  let rec differs a =
    if a = Rk_mem.ram_size then None
    else
      let m = Rk_mem.ram_byte mem a and o = Commits.Mem_fold.byte memory.image a in
      if o = Some m then differs (a + 1) else Some (a, m, o)
  in
  {
    lockstep;
    epochs = ran;
    cut = !cut;
    counts = memory.counts;
    device_writes = Rk_mem.device_writes mem;
    ram_differs = differs 0;
  }

let run ?plant ?all ~rom ?ram (capture : Observe.capture) =
  let frames = Array.of_list capture.frames in
  let frame n =
    let n = Rk86_clock.to_int n in
    if n >= Array.length frames then invalid_arg "Lockstep_rk86: no such T-state" else frames.(n)
  in
  run_events ?plant ?all ~rom ?ram
    ~frames:
      {
        cycle = (fun n -> fst (frame n));
        hlda = (fun n -> (snd (frame n)).Frame.hlda = Some true);
        time =
          (fun n ->
            let n = Rk86_clock.to_int n in
            if n < Array.length frames then Some (snd frames.(n)).Frame.time else None);
        release = ignore;
      }
    (List.to_seq capture.events)

let run_trace ?plant ?all ~rom ?ram binding trace =
  let table = Hashtbl.create 256 and order = Queue.create () and count = ref Rk86_clock.zero in
  let on_frame ~cycle f =
    Hashtbl.replace table !count (cycle, f);
    Queue.add !count order;
    count := Rk86_clock.add_int !count 1
  in
  let frame n =
    match Hashtbl.find_opt table n with
    | Some f -> f
    | None -> invalid_arg "Lockstep_rk86: T-state outside the window"
  in
  let release n =
    while match Queue.peek_opt order with Some k -> Rk86_clock.O.(k < n) | None -> false do
      Hashtbl.remove table (Queue.take order)
    done
  in
  let frames =
    {
      cycle = (fun n -> fst (frame n));
      hlda = (fun n -> (snd (frame n)).Frame.hlda = Some true);
      time = (fun n -> Option.map (fun (_, f) -> f.Frame.time) (Hashtbl.find_opt table n));
      release;
    }
  in
  Result.map fst
    (Observe.with_events ~on_frame binding trace (fun events ->
         run_events ?plant ?all ~rom ?ram ~frames events))
