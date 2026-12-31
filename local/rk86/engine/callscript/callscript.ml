module Clock = Rk86_clock
module Samples = Rk86_stream.Samples

type op =
  | Create of { tier : Samples.tier; keep : int list; watch : int list; image : string option }
  | Tier of { tier : Samples.tier; keep : int list }
  | Stage of { sha256 : string; image : string }
  | Action of { cycle : Clock.t; kind : int; a : int64; b : int64 }
  | Run of { clocks : int; stop : int }
  | Break of { addr : int; on : bool }
  | Ram of { addr : int; len : int }
  | Rom of { addr : int; len : int }
  | Shadowed
  | Seed of Clock.t
  | Close

let numbers l = String.concat "," (List.map string_of_int l)
let tier_name = function Samples.Full -> "full" | Console -> "console"

let print = function
  | Create { tier; keep; watch; image } ->
      Printf.sprintf "create %s keep=%s watch=%s image=%s" (tier_name tier) (numbers keep)
        (numbers watch)
        (Option.value image ~default:"zero")
  | Tier { tier; keep } -> Printf.sprintf "tier %s keep=%s" (tier_name tier) (numbers keep)
  | Stage { sha256; image } -> Printf.sprintf "stage %s %s" sha256 image
  | Action { cycle; kind; a; b } ->
      Printf.sprintf "action %s %d %Ld %Ld" (Clock.to_string cycle) kind a b
  | Run { clocks; stop } -> Printf.sprintf "run %d %d" clocks stop
  | Break { addr; on } -> Printf.sprintf "break %d %d" addr (Bool.to_int on)
  | Ram { addr; len } -> Printf.sprintf "ram %d %d" addr len
  | Rom { addr; len } -> Printf.sprintf "rom %d %d" addr len
  | Shadowed -> "shadowed"
  | Seed c -> "seed " ^ Clock.to_string c
  | Close -> "close"

exception Bad of string

let bad fmt = Printf.ksprintf (fun s -> raise (Bad s)) fmt
let digits s = s <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) s

let number s =
  match if digits s then int_of_string_opt s else None with
  | Some n -> n
  | None -> bad "not a number: %S" s

(* a run may be longer than an int of 32 bits holds, and ends at its stop anyway *)
let length s =
  match if digits s then int_of_string_opt s else None with
  | Some n -> n
  | None -> if digits s then max_int else bad "not a number: %S" s

let clock s =
  match if digits s then Clock.of_string s else None with
  | Some c -> c
  | None -> bad "not a clock: %S" s

let int64 s =
  let unsigned =
    if String.starts_with ~prefix:"-" s then String.sub s 1 (String.length s - 1) else s
  in
  match if digits unsigned then Int64.of_string_opt s else None with
  | Some n -> n
  | None -> bad "not a 64-bit number: %S" s

let stops s =
  let n = number s in
  if n > 0x3f then bad "not a stop mask: %S" s;
  n

let flag s = match s with "0" -> false | "1" -> true | _ -> bad "not 0 or 1: %S" s

(* a file next to the script, never a path *)
let file s =
  if s = "" || s.[0] = '.' || String.contains s '/' then bad "not a file name: %S" s;
  s

let list name s =
  let prefix = name ^ "=" in
  if not (String.starts_with ~prefix s) then bad "expected %s..." prefix;
  match String.sub s (String.length prefix) (String.length s - String.length prefix) with
  | "" -> []
  | l -> List.map number (String.split_on_char ',' l)

let tier_of_word : string -> Samples.tier = function
  | "full" -> Full
  | "console" -> Console
  | t -> bad "unknown tier %S" t

let op_of_words = function
  | [ "create"; tier; keep; watch; image ] ->
      let tier = tier_of_word tier in
      let image =
        match String.split_on_char '=' image with
        | [ "image"; "zero" ] -> None
        | [ "image"; f ] -> Some (file f)
        | _ -> bad "expected image=..."
      in
      Create { tier; keep = list "keep" keep; watch = list "watch" watch; image }
  | [ "tier"; tier; keep ] -> Tier { tier = tier_of_word tier; keep = list "keep" keep }
  | [ "stage"; sha256; image ] -> Stage { sha256; image = file image }
  | [ "action"; cycle; kind; a; b ] ->
      Action { cycle = clock cycle; kind = number kind; a = int64 a; b = int64 b }
  | [ "run"; clocks; stop ] -> Run { clocks = length clocks; stop = stops stop }
  | [ "break"; addr; on ] -> Break { addr = number addr; on = flag on }
  | [ "ram"; addr; len ] -> Ram { addr = number addr; len = number len }
  | [ "rom"; addr; len ] -> Rom { addr = number addr; len = number len }
  | [ "shadowed" ] -> Shadowed
  | [ "seed"; c ] -> Seed (clock c)
  | [ "close" ] -> Close
  | w -> bad "unknown operation %S" (String.concat " " w)

let parse text =
  let lines = String.split_on_char '\n' text in
  let lines = match List.rev lines with "" :: rest -> List.rev rest | _ -> lines in
  let rec go n acc = function
    | [] -> Ok (List.rev acc)
    | l :: rest -> (
        match op_of_words (String.split_on_char ' ' l) with
        | op -> go (n + 1) (op :: acc) rest
        | exception Bad m -> Error (Printf.sprintf "line %d: %s" n m))
  in
  go 1 [] lines

module type Abi = sig
  type engine

  val roles : unit -> string
  val create : tier:Samples.tier -> keep:int list -> watch:int list -> image:string -> engine
  val set_tier : engine -> tier:Samples.tier -> keep:int list -> int
  val stage : engine -> image:string -> sha256:string -> int
  val action : engine -> cycle:Clock.t -> kind:int -> a:int64 -> b:int64 -> int
  val run : engine -> clocks:int -> stop:int -> string
  val hits : engine -> int
  val break : engine -> addr:int -> on:bool -> int
  val cycle : engine -> Clock.t
  val ram : engine -> int -> int
  val rom : engine -> int -> int
  val shadowed : engine -> int
  val seed : engine -> cycle:Clock.t -> unit
  val close : engine -> unit
end

type reply = { line : string; bytes : string }

let digested name length bytes rest =
  { line = Printf.sprintf "%s %d %s%s" name length (I8080_core.Sha256.hex bytes) rest; bytes }

module Make (A : Abi) = struct
  type t = {
    images : string -> string;
    mutable engine : A.engine option;
    mutable ran : op list;  (** newest first *)
  }

  let create ~images = { images; engine = None; ran = [] }

  let engine t =
    match t.engine with Some e -> e | None -> invalid_arg "Callscript: there is no engine"

  let cycle t = A.cycle (engine t)
  let script t = String.concat "" (List.rev_map (fun op -> print op ^ "\n") t.ran)
  let plain line = { line; bytes = "" }
  let image t file = Rk86_spec.Ram.image (t.images file)

  (* the bytes from [addr] up to [len] or the first the engine refuses *)
  let read name get ~addr ~len =
    let b = Buffer.create len in
    let rec go i =
      if i < len then
        let v = get (addr + i) in
        if v >= 0 then begin
          Buffer.add_uint8 b v;
          go (i + 1)
        end
    in
    go 0;
    digested name (Buffer.length b) (Buffer.contents b) ""

  let exec t = function
    | Create { tier; keep; watch; image = file } ->
        let roles = Samples.roles Samples.Full in
        let header = { Samples.tier; roles = List.map (List.nth roles) keep; watch } in
        let header = Samples.Writer.header (Samples.Writer.create header) in
        let image = match file with Some f -> image t f | None -> Rk86_spec.Ram.image "" in
        t.engine <- Some (A.create ~tier ~keep ~watch ~image);
        {
          line = Printf.sprintf "create %s %s" (I8080_core.Sha256.hex header) (A.roles ());
          bytes = header;
        }
    | Tier { tier; keep } -> plain (Printf.sprintf "tier %d" (A.set_tier (engine t) ~tier ~keep))
    | Stage { sha256; image = file } ->
        plain (Printf.sprintf "stage %d" (A.stage (engine t) ~image:(image t file) ~sha256))
    | Action { cycle; kind; a; b } ->
        plain (Printf.sprintf "action %d" (A.action (engine t) ~cycle ~kind ~a ~b))
    | Run { clocks; stop } ->
        let e = engine t in
        let batch = A.run e ~clocks ~stop in
        digested "run" (String.length batch) batch
          (Printf.sprintf " %s %d" (Clock.to_string (A.cycle e)) (A.hits e))
    | Break { addr; on } -> plain (Printf.sprintf "break %d" (A.break (engine t) ~addr ~on))
    | Ram { addr; len } -> read "ram" (A.ram (engine t)) ~addr ~len
    | Rom { addr; len } -> read "rom" (A.rom (engine t)) ~addr ~len
    | Shadowed -> plain (Printf.sprintf "shadowed %d" (A.shadowed (engine t)))
    | Seed cycle ->
        let e = engine t in
        A.seed e ~cycle;
        plain ("seed " ^ Clock.to_string (A.cycle e))
    | Close ->
        A.close (engine t);
        t.engine <- None;
        plain "close"

  let step t op =
    let r = exec t op in
    t.ran <- op :: t.ran;
    r
end

module type Seeded = sig
  include Rk86_session.Engine.S

  val seed : t -> Clock.t -> unit
end

type caps = { ram : bool; rom : bool; shadow : bool }

let all_caps = { ram = true; rom = true; shadow = true }

module Adapter (E : Seeded) = struct
  module Session = Rk86_session.Session

  type t = {
    caps : caps;
    images : string -> string;
    mutable staged : (string * string) list;  (** digest and image, by stage index *)
    mutable engine : E.t option;
  }

  let create ?(caps = all_caps) ~images () = { caps; images; staged = []; engine = None }

  let engine t =
    match t.engine with Some e -> e | None -> invalid_arg "Callscript: there is no engine"

  (* an accessor the run requires must be there, and one it expects absent must not be *)
  let accessor name ~required = function
    | Some a when required -> Some a
    | None when not required -> None
    | Some _ ->
        failwith
          (Printf.sprintf "Callscript: the engine reads the %s, which was expected absent" name)
    | None ->
        failwith
          (Printf.sprintf "Callscript: the engine does not read the %s, which is required" name)

  let read name get ~required ~addr ~len ~limit =
    match accessor name ~required get with
    | None -> { line = name ^ " unavailable"; bytes = "" }
    | Some read ->
        let len = max 0 (min len (limit - addr)) in
        digested name len (String.init len (fun i -> Char.chr (read (addr + i)))) ""

  let contents t = function Some f -> t.images f | None -> ""

  (* the session's action for a kind of the C ABI; none for what an engine cannot be asked *)
  let action t ~kind ~a ~b : Session.action option =
    match kind with
    | 0 -> Some (Keys { keys = a; modifiers = Int64.to_int b })
    | 1 -> Some Reset
    | 2 ->
        Option.map
          (fun (sha256, _) -> Session.Load { sha256; entry = 0 })
          (List.nth_opt t.staged (Int64.to_int a))
    | _ -> None

  let keeps tier keep =
    let roles = List.map fst (Samples.roles Samples.Full) in
    List.map (List.nth_opt roles) keep = List.map (fun (n, _) -> Some n) (Samples.roles tier)

  let step t = function
    | Create { tier; keep; watch; image } ->
        if not (keeps tier keep) then
          invalid_arg "Callscript: an engine sends the roles of its tier";
        let images ~sha256 = List.assoc sha256 t.staged in
        let e = E.create ~tier ~watch ~images ~image:(contents t image) () in
        t.engine <- Some e;
        t.staged <- [];
        let header = E.header_bytes e in
        { line = "create " ^ I8080_core.Sha256.hex header; bytes = header }
    | Tier { tier; keep } ->
        let e = engine t in
        if keeps tier keep then begin
          E.set_tier e tier;
          let header = E.header_bytes e in
          { line = "tier " ^ I8080_core.Sha256.hex header; bytes = header }
        end
        else { line = "refused"; bytes = "" }
    | Stage { sha256; image } ->
        t.staged <- t.staged @ [ (sha256, t.images image) ];
        { line = "stage"; bytes = "" }
    | Action { cycle; kind; a; b } -> (
        let e = engine t in
        if not (Clock.equal cycle (E.cycle e)) then
          invalid_arg
            (Printf.sprintf "Callscript: an action at clock %s, the engine is at %s"
               (Clock.to_string cycle)
               (Clock.to_string (E.cycle e)));
        match action t ~kind ~a ~b with
        | Some action ->
            E.apply e action;
            { line = "action"; bytes = "" }
        | None -> { line = "refused"; bytes = "" })
    | Run { clocks; stop } ->
        let e = engine t in
        let batch =
          E.run e ~clocks:(min clocks 0x7fff_ffff) ~stop:(Rk86_session.Stop.of_int stop) ()
        in
        digested "run" (String.length batch) batch
          (Printf.sprintf " %s %d"
             (Clock.to_string (E.cycle e))
             (Rk86_session.Stop.to_int (E.hits e)))
    | Break { addr; on } -> (
        match E.set_break (engine t) addr on with
        | () -> { line = "break"; bytes = "" }
        | exception Invalid_argument _ -> { line = "refused"; bytes = "" })
    | Ram { addr; len } ->
        read "ram" (E.ram (engine t)) ~required:t.caps.ram ~addr ~len ~limit:Rk86_spec.Ram.words
    | Rom { addr; len } ->
        read "rom" (E.rom (engine t)) ~required:t.caps.rom ~addr ~len ~limit:0x800
    | Shadowed -> (
        match accessor "shadow state" ~required:t.caps.shadow (E.shadowed (engine t)) with
        | Some flag -> { line = Printf.sprintf "shadowed %d" (Bool.to_int flag); bytes = "" }
        | None -> { line = "shadowed unavailable"; bytes = "" })
    | Seed cycle ->
        let e = engine t in
        E.seed e cycle;
        { line = "seed " ^ Clock.to_string (E.cycle e); bytes = "" }
    | Close ->
        E.close (engine t);
        t.engine <- None;
        { line = "close"; bytes = "" }
end
