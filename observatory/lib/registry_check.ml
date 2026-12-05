type ports = { scopes : string list list; unobserved : (string * string) list }

type problem =
  | Unresolved of Discover.probe * int list
  | Unregistered of Ovcd_signals.t
  | Stale of string
  | Both of string
  | No_reason of string
  | No_ports of string list

let dotted = String.concat "."

let port_problems ports (probes : Discover.probe list) (sigs : Ovcd_signals.t list) =
  let in_scope scope (s : Ovcd_signals.t) =
    match List.rev s.parts with _ :: outer -> List.rev outer = scope | [] -> false
  in
  let declared = List.filter (fun s -> List.exists (fun c -> in_scope c s) ports.scopes) sigs in
  let bound path = List.exists (fun (p : Discover.probe) -> dotted p.path = path) probes in
  let empty =
    List.filter_map
      (fun c -> if List.exists (in_scope c) sigs then None else Some (No_ports c))
      ports.scopes
  in
  let unregistered =
    List.filter_map
      (fun (s : Ovcd_signals.t) ->
        if bound s.path || List.mem_assoc s.path ports.unobserved then None
        else Some (Unregistered s))
      declared
  in
  let listed =
    List.concat_map
      (fun (path, why) ->
        (if List.exists (fun (s : Ovcd_signals.t) -> s.path = path) declared then []
         else [ Stale path ])
        @ (if bound path then [ Both path ] else [])
        @ if String.trim why = "" then [ No_reason path ] else [])
      ports.unobserved
  in
  empty @ unregistered @ listed

let check ?ports (probes : Discover.probe list) sigs =
  let unresolved =
    List.filter_map
      (fun (p : Discover.probe) ->
        if Discover.find sigs p = Discover.Present then None
        else
          let widths =
            List.filter_map
              (fun (s : Ovcd_signals.t) -> if s.parts = p.path then Some s.width else None)
              sigs
          in
          Some (Unresolved (p, widths)))
      probes
  in
  unresolved @ match ports with Some c -> port_problems c probes sigs | None -> []

type source = Json_manifest | Ocaml_binding

(* signals of the registered width named like the registered leaf, or like the role; else whatever
   has a like name, at any width *)
let candidates sigs (p : Discover.probe) =
  let moved path =
    match Discover.find sigs { p with path } with Moved l -> l | Present | Missing -> []
  in
  match moved p.path with
  | [] -> (
      match moved [ p.name ] with
      | [] -> List.filter (fun (s : Ovcd_signals.t) -> s.parts <> p.path) (Discover.nearest sigs p)
      | l -> l)
  | l -> l

let suggestions source sigs (p : Discover.probe) =
  match source with
  | Json_manifest -> List.map (( ^ ) "  ") (Option.to_list (Discover.hint sigs p))
  | Ocaml_binding -> (
      let line (s : Ovcd_signals.t) =
        Printf.sprintf "    %s = %S;%s" p.name s.path
          (if s.width = p.width then "" else Printf.sprintf " (* width %d *)" s.width)
      in
      match candidates sigs p with
      | [] -> [ "  no signal of a like name" ]
      | l -> "  candidates:" :: List.map line l)

let describe source sigs = function
  | Unresolved (p, widths) ->
      let what =
        match widths with
        | [] -> Printf.sprintf "%s: %s (width %d) is not declared" p.name (dotted p.path) p.width
        | w :: _ ->
            Printf.sprintf "%s: %s is declared with width %d, registered with %d" p.name
              (dotted p.path) w p.width
      in
      what :: suggestions source sigs p
  | Unregistered s ->
      [
        Printf.sprintf "port %s (width %d) is neither bound nor listed as unobserved" s.path s.width;
        "  bind it, or list it with the reason:";
        Printf.sprintf "    (%S, \"\");" s.path;
      ]
  | Stale path -> [ Printf.sprintf "%s is listed as unobserved but is not a port" path ]
  | Both path -> [ Printf.sprintf "%s is listed as unobserved and is bound" path ]
  | No_reason path -> [ Printf.sprintf "%s is listed as unobserved without a reason" path ]
  | No_ports scope -> [ Printf.sprintf "no port is declared in scope %s" (dotted scope) ]
