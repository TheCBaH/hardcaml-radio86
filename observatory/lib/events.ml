include I8080_core.Events
module J = Hwfrp_sinks.Json

let render = J.to_string
let hex w = function None -> J.Null | Some v -> J.Str (Printf.sprintf "0x%0*x" w v)
let clock c = J.Int (Rk86_clock.to_int c)

let regs_json = function
  | None -> J.Null
  | Some r -> J.Obj (List.map (fun n -> (n, hex (width_of n) (Regs.get r n))) Regs.names)

let cycle_fields (c : Bus.cycle) =
  [
    ("epoch", J.Int c.epoch);
    ("seq", J.Int c.seq);
    ("kind", J.Str (Bus.kind_name c.kind));
    ("status", hex 2 c.status);
    ("addr", hex 4 c.addr);
    ("data", hex 2 c.data);
    ("first", clock c.first);
    ("last", clock c.last);
    ("waits", J.Int c.waits);
  ]

let changes_json (i : Instr.t) =
  match (i.before, i.after) with
  | Some b, Some a ->
      J.List
        (List.map
           (fun (n, x, y) ->
             J.Obj [ ("reg", J.Str n); ("from", hex (width_of n) x); ("to", hex (width_of n) y) ])
           (Regs.changes b a))
  | _ -> J.Null

let header (m : Manifest.t) =
  render
    (J.Obj
       [
         ("format", J.Str "i8080-events/1"); ("manifest", J.Str m.id); ("profile", J.Str m.profile);
       ])

let to_value = function
  | End { tstates; first_t1 } ->
      Some
        (J.Obj
           [
             ("ev", J.Str "end");
             ("tstates", clock tstates);
             ("first_t1", match first_t1 with Some n -> clock n | None -> J.Null);
           ])
  | Bus (Bus.Start _) -> None
  | Bus (Bus.Reset { epoch; at }) ->
      Some (J.Obj [ ("ev", J.Str "reset"); ("epoch", J.Int epoch); ("at", clock at) ])
  | Bus (Bus.Done c) -> Some (J.Obj (("ev", J.Str "transfer") :: cycle_fields c))
  | Bus (Bus.Abandoned { cycle; why }) ->
      Some (J.Obj ((("ev", J.Str "abandoned") :: cycle_fields cycle) @ [ ("why", J.Str why) ]))
  | Bus (Bus.Note { at; msg }) | Instr (Instr.Note { at; msg }) ->
      Some (J.Obj [ ("ev", J.Str "note"); ("at", clock at); ("msg", J.Str msg) ])
  | Instr (Instr.Halt_evidence { first; samples }) ->
      Some
        (J.Obj
           [
             ("ev", J.Str "halt_evidence");
             ("first", clock first);
             ( "samples",
               J.List
                 (List.map
                    (fun (n, a, pc) -> J.Obj [ ("n", clock n); ("a", hex 4 a); ("pc", hex 4 pc) ])
                    samples) );
           ])
  | Instr (Instr.Instruction i) ->
      Some
        (J.Obj
           [
             ("ev", J.Str "instr");
             ("idx", clock i.idx);
             ("epoch", J.Int i.epoch);
             ("pc", hex 4 i.pc);
             ("bytes", J.Str (bytes_text i.bytes));
             ("text", match i.text with Some t -> J.Str t | None -> J.Null);
             ("first", clock i.first);
             ("last", clock i.last);
             ("tstates", J.Int i.tstates);
             ("transfers", J.List (List.map (fun (c : Bus.cycle) -> J.Int c.seq) i.accesses));
             ("before", regs_json i.before);
             ("after", regs_json i.after);
             ("changes", changes_json i);
             ("complete", J.Bool i.complete);
             ("why", if i.complete then J.Null else J.Str i.why);
           ])

let to_json e = Option.map render (to_value e)
