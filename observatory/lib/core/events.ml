type t = Bus of Bus.out | Instr of Instr.out | End of { tstates : int; first_t1 : int option }

let width_of = function "sp" | "pc" -> 4 | _ -> 2
let hexs w = function None -> "~" | Some v -> Printf.sprintf "%0*x" w v
let bytes_text bytes = String.concat " " (List.map (Printf.sprintf "%02x") bytes)

let to_text = function
  | End { tstates; first_t1 } ->
      Some
        (Printf.sprintf "end tstates=%d first_t1=%s" tstates
           (match first_t1 with Some n -> string_of_int n | None -> "none"))
  | Bus (Bus.Start _) -> None
  | Bus (Bus.Reset { epoch; at }) -> Some (Printf.sprintf "reset epoch=%d at=%d" epoch at)
  | Bus (Bus.Done c) ->
      Some
        (Printf.sprintf "xfer %-11s a=%s d=%s T%d-%d waits=%d" (Bus.kind_name c.kind)
           (hexs 4 c.addr) (hexs 2 c.data) c.first c.last c.waits)
  | Bus (Bus.Abandoned { cycle = c; why }) ->
      Some
        (Printf.sprintf "abandoned %-11s a=%s d=%s T%d-%d waits=%d: %s" (Bus.kind_name c.kind)
           (hexs 4 c.addr) (hexs 2 c.data) c.first c.last c.waits why)
  | Bus (Bus.Note { at; msg }) | Instr (Instr.Note { at; msg }) ->
      Some (Printf.sprintf "note at=%d %s" at msg)
  | Instr (Instr.Halt_evidence { first; samples }) ->
      Some
        (Printf.sprintf "halt-evidence first=%d %s" first
           (String.concat " "
              (List.map
                 (fun (n, a, pc) -> Printf.sprintf "n=%d:a=%s,pc=%s" n (hexs 4 a) (hexs 4 pc))
                 samples)))
  | Instr (Instr.Instruction i) ->
      let regs =
        match (i.before, i.after) with
        | Some b, Some a ->
            String.concat " "
              (List.map
                 (fun (n, x, y) ->
                   Printf.sprintf "%s:%s->%s" n (hexs (width_of n) x) (hexs (width_of n) y))
                 (Regs.changes b a))
        | _ -> "regs=unobserved"
      in
      Some
        (Printf.sprintf "instr #%d %s: %s [%s] T%d-%d %dT %s%s" i.idx (hexs 4 i.pc)
           (Option.value i.text ~default:"?")
           (bytes_text i.bytes) i.first i.last i.tstates regs
           (if i.complete then "" else " INCOMPLETE: " ^ i.why))

let is_instruction = function Instr (Instr.Instruction i) -> Some i | _ -> None
let transfers l = List.filter_map (function Bus (Bus.Done c) -> Some c | _ -> None) l
let instructions l = List.filter_map is_instruction l
