module type Env = sig
  val args : string list

  val read : string -> string
  (** A whole file, one byte a character. *)
end

module Make (E : Rk86_session.Engine.S) (Env : Env) = struct
  (* a call script (§ callscript) over the engine; with [corrupt], a byte read from RAM is wrong *)
  let adapter ~corrupt path =
    let module Damaged = struct
      include E

      let pending = ref corrupt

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

  let main () =
    match Env.args with
    | [ "adapter"; script ] -> adapter ~corrupt:false script
    | [ "adapter"; "--corrupt-read"; script ] -> adapter ~corrupt:true script
    | _ -> failwith "usage: adapter [--corrupt-read] <script>"
end
