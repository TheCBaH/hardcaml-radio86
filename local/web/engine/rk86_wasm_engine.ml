module Clock = Rk86_clock
module Samples = Rk86_stream.Samples
module Engine = Rk86_session.Engine
module Session = Rk86_session.Session
module Stop = Rk86_session.Stop

module type Shim = sig
  type handle

  val roles : unit -> string
  val create : tier:int -> keep:int array -> watch:int array -> image:string -> handle
  val set_tier : handle -> tier:int -> keep:int array -> int
  val stage : handle -> image:string -> sha256:string -> int
  val keys : handle -> cycle:float -> low:int -> high:int -> modifiers:int -> int
  val reset : handle -> cycle:float -> int
  val load : handle -> cycle:float -> index:int -> int
  val run : handle -> clocks:int -> stop:int -> string
  val hits : handle -> int
  val set_break : handle -> addr:int -> on:int -> int
  val cycle : handle -> float
  val ram : handle -> int -> int
  val rom : handle -> int -> int
  val shadowed : handle -> int
  val seed : handle -> cycle:float -> int
  val close : handle -> unit
end

(* a clock as the shim takes it, a number of JavaScript *)
let number c = Int64.to_float (Clock.to_int64 c)
let clock n = Clock.of_int64 (Int64.of_float n)

let roles_text roles =
  String.concat "," (List.map (fun (name, width) -> Printf.sprintf "%s:%d" name width) roles)

module type S = sig
  include Engine.S

  val seed : t -> Clock.t -> unit
end

let tier_code : Samples.tier -> int = function Full -> 0 | Console -> 1

(* the Full index of each role the tier sends *)
let keep (header : Samples.header) =
  let full = List.map fst (Samples.roles Samples.Full) in
  Array.of_list
    (List.map (fun (name, _) -> Option.get (List.find_index (String.equal name) full)) header.roles)

module Make (S : Shim) : S = struct
  type t = {
    h : S.handle;
    mutable header : Samples.header;
    images : sha256:string -> string;
    mutable schedule : Session.Schedule.t;
    mutable cycle : Clock.t;
    mutable closed : bool;
  }

  let create ~tier ?(watch = Rk86_stream.Observe.Watch.monitor) ?(images = Engine.no_images) ~image
      () =
    if S.roles () <> roles_text (Samples.roles Samples.Full) then
      failwith "the stub's roles differ from the sample stream's";
    let header = Samples.header ~tier ~watch in
    let h =
      S.create ~tier:(tier_code tier) ~keep:(keep header) ~watch:(Array.of_list header.watch)
        ~image:(Rk86_spec.Ram.image image)
    in
    { h; header; images; schedule = Session.Schedule.initial; cycle = Clock.zero; closed = false }

  let header t = t.header
  let header_bytes t = Samples.Writer.header (Samples.Writer.create t.header)

  let set_tier t tier =
    if tier <> t.header.tier then begin
      let header = Samples.header ~tier ~watch:t.header.watch in
      if S.set_tier t.h ~tier:(tier_code tier) ~keep:(keep header) <> 0 then
        invalid_arg "Rk86_wasm_engine.set_tier";
      t.header <- header
    end

  let queued rc = if rc <> 0 then invalid_arg "Rk86_wasm_engine.apply"

  let apply t (action : Session.action) =
    let admit () = t.schedule <- Engine.admit t.schedule ~at:t.cycle action in
    match action with
    | Stop | Checkpoint _ -> ()
    | Keys { keys; modifiers } ->
        admit ();
        (* an int of JavaScript holds 32 bits of the matrix *)
        let low = Int64.to_int (Int64.logand keys 0xffff_ffffL)
        and high = Int64.to_int (Int64.shift_right_logical keys 32) in
        queued (S.keys t.h ~cycle:(number t.cycle) ~low ~high ~modifiers)
    | Reset ->
        admit ();
        queued (S.reset t.h ~cycle:(number t.cycle))
    | Load { sha256; _ } ->
        let image = Engine.load_image ~images:t.images ~sha256 in
        admit ();
        let index = S.stage t.h ~image ~sha256 in
        queued (S.load t.h ~cycle:(number t.cycle) ~index)

  let run t ~clocks ?(stop = Stop.none) () =
    if clocks < 1 then invalid_arg "Rk86_engine.run: clocks must be at least 1";
    let batch = S.run t.h ~clocks ~stop:(Stop.to_int stop) in
    t.cycle <- clock (S.cycle t.h);
    batch

  let hits t = Stop.of_int (S.hits t.h)

  let set_break t addr on =
    if S.set_break t.h ~addr ~on:(Bool.to_int on) <> 0 then invalid_arg "Rk86_wasm_engine.set_break"

  let cycle t = t.cycle

  let seed t cycle =
    if S.seed t.h ~cycle:(number cycle) <> 0 then invalid_arg "Rk86_wasm_engine.seed";
    t.cycle <- cycle

  let ram t =
    Some
      (fun address -> match S.ram t.h address with -1 -> invalid_arg "Rk86_engine.ram" | v -> v)

  let rom t =
    Some
      (fun address -> match S.rom t.h address with -1 -> invalid_arg "Rk86_engine.rom" | v -> v)

  let shadowed t = Some (S.shadowed t.h <> 0)

  let close t =
    if not t.closed then begin
      t.closed <- true;
      S.close t.h
    end
end
