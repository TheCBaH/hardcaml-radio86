open Hardcaml
module Samples = Rk86_observe.Samples
module Roles = Rk86_observe.Roles

type source = Rst | Out of Bits.t ref

let reader ~rst_in (o : Bits.t ref Rk86.Top.O.t) =
  let ports = Rk86.Top.O.(to_list port_names_and_widths) in
  let refs = Rk86.Top.O.to_list o in
  let find name =
    match List.find_index (fun (n, _) -> n = name) ports with
    | Some k -> List.nth refs k
    | None -> invalid_arg ("Rk86_engine.Dense: the machine has no output " ^ name)
  in
  let source path =
    match String.split_on_char '.' path with
    | [ "inputs"; "rst_in" ] -> Rst
    | [ "outputs"; name ] -> Out (find name)
    | _ -> invalid_arg ("Rk86_engine.Dense: no source for " ^ path)
  in
  let binding : Rk86_observe.Profile.binding = Rk86_observe.Bindings.top in
  let named = List.combine (Roles.to_list Roles.port_names) (Roles.to_list binding.paths) in
  let sources =
    Array.of_list
      (List.filter_map
         (fun (name, path) -> if name = "clock" then None else Some (name, source path))
         named)
  in
  if Array.to_list (Array.map fst sources) <> List.map fst (Samples.roles Samples.Full) then
    invalid_arg "Rk86_engine.Dense: the roles differ from the sample stream's";
  let reads =
    Array.map
      (fun (_, s) ->
        match s with Rst -> fun () -> Bits.to_int !rst_in | Out r -> fun () -> Bits.to_int !r)
      sources
  in
  fun dense -> Array.iteri (fun k read -> dense.(k) <- read ()) reads
