module type Env = sig
  val args : string list

  val read : string -> string
  (** A whole file, one byte a character. *)

  val now_ms : unit -> float

  val caps : Callscript.caps
  (** The memory this engine reads. *)
end

module Tier_check = Rk86_tier_check

module Make (E : Callscript.Seeded) (Env : Env) = struct
  module Loop_check = Rk86_loop_check.Make (E) (Env)
  module Tiers = Tier_check.Make (E)
  module Retier = Rk86_retier_check.Make (E) (Env)

  type damage = No | Read | Rom | Shadow | Hits

  (* a call script (§ callscript) over the engine. [damage] makes the first RAM or ROM byte read, the
     first shadow flag or the first hit set wrong, and [without] takes an accessor from the engine,
     whatever else it reports: the comparison must fail *)
  let adapter ~caps ~damage ~without path =
    let module Damaged = struct
      include E

      let once on =
        let pending = ref on in
        fun () ->
          let p = !pending in
          pending := false;
          p

      let read_pending = once (damage = Read)
      let rom_pending = once (damage = Rom)
      let shadow_pending = once (damage = Shadow)
      let hits_pending = once (damage = Hits)

      let flip pending read =
        Option.map
          (fun read address ->
            let v = read address in
            if pending () then v lxor 1 else v)
          read

      let lacking name = without = Some name
      let ram t = if lacking "ram" then None else flip read_pending (E.ram t)
      let rom t = if lacking "rom" then None else flip rom_pending (E.rom t)

      let shadowed t =
        if lacking "shadow" then None
        else Option.map (fun f -> if shadow_pending () then not f else f) (E.shadowed t)

      let hits t =
        let h = E.hits t in
        if hits_pending () then Rk86_session.Stop.of_int (Rk86_session.Stop.to_int h lxor 1) else h
    end in
    let module Runner = Callscript.Adapter (Damaged) in
    let ops =
      match Callscript.parse (Env.read path) with
      | Ok ops -> ops
      | Error m -> failwith (path ^ ": " ^ m)
    in
    let images f = Env.read (Filename.concat (Filename.dirname path) f) in
    let t = Runner.create ~caps ~images () in
    List.iter (fun op -> print_endline (Runner.step t op).line) ops

  let adaptive = function
    | "fixed" -> false
    | "adaptive" -> true
    | m -> failwith ("not a mode: " ^ m)

  let capabilities = function
    | "ram" -> fun c -> { c with Callscript.ram = true }
    | "rom" -> fun c -> { c with Callscript.rom = true }
    | "shadow" -> fun c -> { c with Callscript.shadow = true }
    | c -> failwith ("not a capability: " ^ c)

  (* [--caps ram,rom,shadow] the accessors required (those of Env by default), [--without <one>] and
     [--corrupt-read|rom|shadow|hits] *)
  let rec options ~caps ~damage ~without = function
    | "--caps" :: l :: rest ->
        let none = { Callscript.ram = false; rom = false; shadow = false } in
        let caps =
          List.fold_left
            (fun c n -> capabilities n c)
            none
            (if l = "" then [] else String.split_on_char ',' l)
        in
        options ~caps ~damage ~without rest
    | "--without" :: name :: rest -> options ~caps ~damage ~without:(Some name) rest
    | "--corrupt-read" :: rest -> options ~caps ~damage:Read ~without rest
    | "--corrupt-rom" :: rest -> options ~caps ~damage:Rom ~without rest
    | "--corrupt-shadow" :: rest -> options ~caps ~damage:Shadow ~without rest
    | "--corrupt-hits" :: rest -> options ~caps ~damage:Hits ~without rest
    | [ script ] -> adapter ~caps ~damage ~without script
    | _ -> failwith "usage: adapter [options] <script>"

  let main () =
    match Env.args with
    | [ "tiers" ] -> Tiers.main ()
    | [ "retier" ] -> Retier.main ()
    | "retier-time" :: minutes -> Retier.time (List.map int_of_string minutes)
    | "adapter" :: rest -> options ~caps:Env.caps ~damage:No ~without:None rest
    | [ "loop"; slice; mode ] ->
        Loop_check.session ~slice:(int_of_string slice) ~adaptive:(adaptive mode)
    | [ "loop-seeded"; boundary; slice; mode ] ->
        let boundary =
          match boundary with
          | "31" -> 0x8000_0000L
          | "32" -> 0x1_0000_0000L
          | b -> failwith ("not a boundary: " ^ b)
        in
        Loop_check.seeded ~boundary ~slice:(int_of_string slice) ~adaptive:(adaptive mode)
    | _ ->
        failwith
          "usage: adapter [--caps <list>] [--without <accessor>] [--corrupt-read|rom|shadow|hits] \
           <script> | tiers | retier | retier-time <minutes>... | loop[-seeded <31|32>] <slice> \
           <mode>"
end
