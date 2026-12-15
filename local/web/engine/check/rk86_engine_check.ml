module type Env = sig
  val args : string list

  val read : string -> string
  (** A whole file, one byte a character. *)

  val now_ms : unit -> float
end

module Make (E : Callscript.Seeded) (Env : Env) = struct
  module Loop_check = Rk86_loop_check.Make (E) (Env)

  type damage = No | Read | Hits

  (* a call script (§ callscript) over the engine; with a [damage], the first byte read from RAM or the
     first hit set is wrong *)
  let adapter ~damage path =
    let module Damaged = struct
      include E

      let pending = ref (damage = Read)
      let pending_hits = ref (damage = Hits)

      let hits t =
        let h = E.hits t in
        if !pending_hits then begin
          pending_hits := false;
          Rk86_session.Stop.of_int (Rk86_session.Stop.to_int h lxor 1)
        end
        else h

      let ram t =
        Option.map
          (fun read address ->
            let v = read address in
            if !pending then begin
              pending := false;
              v lxor 1
            end
            else v)
          (E.ram t)
    end in
    let module Runner = Callscript.Adapter (Damaged) in
    let ops =
      match Callscript.parse (Env.read path) with
      | Ok ops -> ops
      | Error m -> failwith (path ^ ": " ^ m)
    in
    let images f = Env.read (Filename.concat (Filename.dirname path) f) in
    let t = Runner.create ~images in
    List.iter (fun op -> print_endline (Runner.step t op).line) ops

  let adaptive = function
    | "fixed" -> false
    | "adaptive" -> true
    | m -> failwith ("not a mode: " ^ m)

  let main () =
    match Env.args with
    | [ "adapter"; script ] -> adapter ~damage:No script
    | [ "adapter"; "--corrupt-read"; script ] -> adapter ~damage:Read script
    | [ "adapter"; "--corrupt-hits"; script ] -> adapter ~damage:Hits script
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
          "usage: adapter [--corrupt-read|--corrupt-hits] <script> | loop[-seeded <31|32>] <slice> \
           <mode>"
end
