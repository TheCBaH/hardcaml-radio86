(* A case: a run of the monitor from RESET over a RAM image, the keys typed to it, the instruction at
   which its RAM is compared and bytes expected there. Files in [cases/] hold one, a statement to a
   line, numbers in hex but for the times, and a comment a line that starts with #:

     fill <hh>                  the byte of the RAM where nothing is loaded; 00 without it
     load <aaaa> <hh>...        bytes of the image from an address
     entry <aaaa>               the address the keys start a program at, and
     break <aaaa>               the breakpoint they set in it: what the case is about
     key <name> [<ms>]          a key by its name in {!Keyboard}, typed after those above it and held
                                as long as {!Keyboard.typing} holds one, or for <ms>; as much time
                                as there passes between one key's release and the next press
     key <name> stamp <k> <n>   the last key, held until <n> CPU clocks after the program of the stamp
                                (cases/stamp_*.case) counts its <k>th field, <k> at least 2
     checkpoint prompt          RAM is compared at the first wait for a key after the prompt that
                                follows the press of the last key, or, without keys, after RESET
     checkpoint <aaaa>          or at the first fetch there from then on
     expect <aaaa> <hh>...      bytes of RAM there
     cutoff write <aaaa>        the screen is the first that begins after the first write to <aaaa>
                                from the checkpoint on, not after the checkpoint and the last key
     stamp <k>                  the stamp of the screen that shows, where no key is held until one

   The first key goes down a gap after the monitor first waits for one. *)

type checkpoint = Prompt | Fetch of int
type cutoff = Release | Write of int
type hold = Clocks of int | Stamp of { count : int; delay : int }  (** CPU clocks *)
type key = { name : string; hold : hold }

type t = {
  fill : int;
  loads : (int * string) list;
  entry : int option;
  breakpoint : int option;
  keys : key list;
  checkpoint : checkpoint;
  expect : (int * string) list;
  cutoff : cutoff;
  stamp : int option;
}

(* 16 MHz / 9 *)
let clocks ms = ms * 16_000 / 9

let hex ~max s =
  match int_of_string_opt ("0x" ^ s) with
  | Some n when n >= 0 && n <= max && s <> "" -> n
  | _ -> failwith (Printf.sprintf "%S is not a hex number up to %x" s max)

let milliseconds s =
  match int_of_string_opt s with
  | Some n when n > 0 && n <= 10_000 -> clocks n
  | _ -> failwith (Printf.sprintf "%S is not a time of 1 to 10000 ms" s)

let bytes addr = function
  | [] -> failwith "no bytes"
  | l ->
      let addr = hex ~max:(Ram.words - 1) addr in
      let s = String.of_seq (Seq.map (fun b -> Char.chr (hex ~max:0xff b)) (List.to_seq l)) in
      if addr + String.length s > Ram.words then failwith "bytes beyond the RAM";
      (addr, s)

(* [loads], [expect] and [keys] newest first *)
let statement c = function
  | [ "fill"; b ] -> { c with fill = hex ~max:0xff b }
  | "load" :: addr :: l -> { c with loads = bytes addr l :: c.loads }
  | "expect" :: addr :: l -> { c with expect = bytes addr l :: c.expect }
  | [ "entry"; a ] -> { c with entry = Some (hex ~max:0xffff a) }
  | [ "break"; a ] -> { c with breakpoint = Some (hex ~max:0xffff a) }
  | "key" :: name :: rest ->
      if Keyboard.find name = None then failwith (Printf.sprintf "no key %S" name);
      let hold =
        match rest with
        | [] -> Clocks Keyboard.hold
        | [ "stamp"; k; n ] -> (
            match (int_of_string_opt k, int_of_string_opt n) with
            | Some count, Some delay when count >= 2 && delay >= 0 -> Stamp { count; delay }
            | _ -> failwith "stamp takes a field count of at least 2 and a delay in clocks")
        | [ ms ] -> Clocks (milliseconds ms)
        | _ -> failwith "a key takes a name and a time"
      in
      { c with keys = { name; hold } :: c.keys }
  | [ "cutoff"; "write"; a ] -> { c with cutoff = Write (hex ~max:(Ram.words - 1) a) }
  | [ "stamp"; k ] -> (
      match int_of_string_opt k with
      | Some k when k >= 2 && k <= 255 -> { c with stamp = Some k }
      | _ -> failwith "a stamp is 2 to 255")
  | [ "checkpoint"; "prompt" ] -> { c with checkpoint = Prompt }
  | [ "checkpoint"; a ] -> { c with checkpoint = Fetch (hex ~max:0xffff a) }
  | _ -> failwith "not a statement"

let empty =
  {
    fill = 0;
    loads = [];
    entry = None;
    breakpoint = None;
    keys = [];
    checkpoint = Prompt;
    expect = [];
    cutoff = Release;
    stamp = None;
  }

(* an error names its line *)
let parse text =
  let read (n, c) line =
    let words = String.split_on_char ' ' (String.trim line) |> List.filter (( <> ) "") in
    match words with
    | [] -> (n + 1, c)
    | w :: _ when w.[0] = '#' -> (n + 1, c)
    | _ -> (
        try (n + 1, statement c words)
        with Failure e -> failwith (Printf.sprintf "line %d: %s" n e))
  in
  try
    let _, c = List.fold_left read (1, empty) (String.split_on_char '\n' text) in
    (match c.keys with
    | _ :: earlier
      when List.exists (fun k -> match k.hold with Stamp _ -> true | Clocks _ -> false) earlier ->
        failwith "only the last key is held until a stamp"
    | _ -> ());
    Ok { c with loads = List.rev c.loads; expect = List.rev c.expect; keys = List.rev c.keys }
  with Failure e -> Error e

(** The stamp the selected screen shows: the one named, or the count of the key held until one. *)
let stamp c =
  match (c.stamp, List.rev c.keys) with
  | Some k, _ -> Some k
  | None, { hold = Stamp { count; _ }; _ } :: _ -> Some count
  | None, _ -> None

(** The RAM image the run starts from: the whole RAM, a later load over an earlier one. *)
let image c =
  let ram = Bytes.make Ram.words (Char.chr c.fill) in
  List.iter (fun (a, s) -> Bytes.blit_string s 0 ram a (String.length s)) c.loads;
  Bytes.to_string ram

type release = At of int | After_stamp of { count : int; delay : int }
type press = { key : string; down : int; up : release }

(** The CPU clocks, counted from the release of RESET, at which each key goes down and up, the first
    a gap after [after]. A key held until a stamp has no time: the run that sees the stamp lets go. *)
let presses c ~after =
  List.fold_left_map
    (fun at (k : key) ->
      let down = at + Keyboard.gap in
      match k.hold with
      | Clocks n -> (down + n, { key = k.name; down; up = At (down + n) })
      | Stamp { count; delay } -> (down, { key = k.name; down; up = After_stamp { count; delay } }))
    after c.keys
  |> snd

(** Those presses as {!Keyboard.Script} takes them. *)
let script presses =
  String.concat ""
    (List.map
       (fun p ->
         Printf.sprintf "key %s down @%d\n%s" p.key p.down
           (match p.up with
           | At up -> Printf.sprintf "key %s up @%d\n" p.key up
           | After_stamp _ -> ""))
       presses)
