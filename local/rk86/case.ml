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

   A game case adds to them (the sequence of {!Game}):

     tape <path> <sha256>       the image: the tape at <path> (from the repository, read at run time,
                                never committed), which must have that digest, over the fill
     ranges <aaaa>-<bbbb> ...   the RAM the machines must agree on at the checkpoint, in place of the
                                monitor's
     attributes compare         the screens are compared with reverse video told apart, not plain
     checkpoint <aaaa> <n>      RAM is compared at the <n>th fetch there after the program is entered
                                and the last key is up
     play <key|none> <ms>       <ms> after that, the key gameplay starts with is pressed, or nothing is
     response <aaaa> <n> <cccc>-<dddd>
                                the program has reacted by the <n>th fetch of <aaaa> after the press:
                                that RAM differs from the checkpoint's

   The first key goes down a gap after the monitor first waits for one. *)

type checkpoint = Prompt | Fetch of int
type cutoff = Release | Write of int
type hold = Clocks of int | Stamp of { count : int; delay : int }  (** CPU clocks *)
type key = { name : string; hold : hold }
type play = { play_key : string option; play_after : int  (** CPU clocks *) }
type response = { addr : int; hit : int; range : int * int }

type t = {
  fill : int;
  loads : (int * string) list;
  entry : int option;
  breakpoint : int option;
  keys : key list;
  checkpoint : checkpoint;
  hits : int;  (** the checkpoint's fetch that counts, from 1 *)
  expect : (int * string) list;
  cutoff : cutoff;
  stamp : int option;
  tape : (string * string) option;  (** path, SHA-256 *)
  ranges : (int * int) list option;
  attributes : bool;
  play : play option;
  response : response option;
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

let range s =
  match String.split_on_char '-' s with
  | [ a; b ] ->
      let a = hex ~max:(Ram.words - 1) a and b = hex ~max:(Ram.words - 1) b in
      if a > b then failwith (Printf.sprintf "%S is a range backwards" s);
      (a, b)
  | _ -> failwith (Printf.sprintf "%S is not a range aaaa-bbbb" s)

let sha256 s =
  if
    String.length s = 64
    && String.for_all (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) s
  then s
  else failwith "a SHA-256 is 64 lowercase hex digits"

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
  | [ "checkpoint"; a; n ] -> (
      match int_of_string_opt n with
      | Some n when n >= 1 && n <= 1_000_000 ->
          { c with checkpoint = Fetch (hex ~max:0xffff a); hits = n }
      | _ -> failwith "a checkpoint takes the fetch that counts, 1 to 1000000")
  | [ "tape"; path; digest ] ->
      if c.tape <> None then failwith "one tape";
      { c with tape = Some (path, sha256 digest) }
  | "ranges" :: (_ :: _ as l) -> { c with ranges = Some (List.map range l) }
  | [ "attributes"; "compare" ] -> { c with attributes = true }
  | [ "play"; key; ms ] ->
      if key <> "none" && Keyboard.find key = None then failwith (Printf.sprintf "no key %S" key);
      let play_after = milliseconds ms in
      if play_after < clocks 60 then failwith "play waits at least 60 ms: three fields";
      { c with play = Some { play_key = (if key = "none" then None else Some key); play_after } }
  | [ "response"; a; n; r ] -> (
      match int_of_string_opt n with
      | Some hit when hit >= 1 && hit <= 1_000_000 ->
          { c with response = Some { addr = hex ~max:0xffff a; hit; range = range r } }
      | _ -> failwith "a response takes the fetch that counts, 1 to 1000000")
  | _ -> failwith "not a statement"

let empty =
  {
    fill = 0;
    loads = [];
    entry = None;
    breakpoint = None;
    keys = [];
    checkpoint = Prompt;
    hits = 1;
    expect = [];
    cutoff = Release;
    stamp = None;
    tape = None;
    ranges = None;
    attributes = false;
    play = None;
    response = None;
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
    (match (c.play, c.response) with
    | None, None -> ()
    | Some _, Some _ ->
        if
          c.entry = None || c.keys = []
          || match c.checkpoint with Fetch _ -> false | Prompt -> true
        then failwith "a game case needs entry, keys and a checkpoint at an address";
        if c.cutoff <> Release || c.stamp <> None || c.expect <> [] then
          failwith "a game case has no cutoff, stamp or expect"
    | _ -> failwith "play and response go together");
    if c.hits <> 1 && c.response = None then failwith "a checkpoint of several fetches is a game's";
    Ok { c with loads = List.rev c.loads; expect = List.rev c.expect; keys = List.rev c.keys }
  with Failure e -> Error e

(** The stamp the selected screen shows: the one named, or the count of the key held until one. *)
let stamp c =
  match (c.stamp, List.rev c.keys) with
  | Some k, _ -> Some k
  | None, { hold = Stamp { count; _ }; _ } :: _ -> Some count
  | None, _ -> None

(* the path of a repository file, found from the working directory upwards: a run starts in the
   repository, a test in its copy of it under _build *)
let locate path =
  let rec up dir n =
    let f = Filename.concat dir path in
    if Sys.file_exists f then Some f
    else if n = 0 || Filename.dirname dir = dir then None
    else up (Filename.dirname dir) (n - 1)
  in
  up (Sys.getcwd ()) 8

(** The tape of a [tape] statement: read at run time, of the digest the case names. Raises [Failure]. *)
let tape_of (path, digest) =
  match locate path with
  | None -> failwith (Printf.sprintf "tape %s: no such file" path)
  | Some file -> (
      let bytes = In_channel.with_open_bin file In_channel.input_all in
      if I8080_trace.Sha256.hex bytes <> digest then
        failwith (Printf.sprintf "tape %s: its SHA-256 is not the case's" path);
      match Tape.parse bytes with
      | Ok t -> t
      | Error e -> failwith (Printf.sprintf "tape %s: %s" path e))

(** The RAM image the run starts from: the whole RAM, the tape over the fill, a later load over an
    earlier one. Raises [Failure] for a tape that is missing, of another digest or invalid. *)
let image c =
  let ram = Bytes.make Ram.words (Char.chr c.fill) in
  Option.iter
    (fun tape ->
      let t = tape_of tape in
      Bytes.blit_string t.Tape.payload 0 ram t.start (String.length t.payload))
    c.tape;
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
