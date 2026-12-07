module Parser = Term_parser
module Kitty = Term_kitty

type t = {
  input : Unix.file_descr;
  output : Unix.file_descr;
  saved : Unix.terminal_io;
  parser : Parser.t;
  probe_timeout : float;
  mutable kitty : Kitty.t;
  mutable size : (int * int) option;
  mutable size_deadline : float option;
  mutable eof : bool;
  mutable stopped : bool;
  mutable handlers : (int * Sys.signal_behavior) list;
}

let active : t list ref = ref []
let winch = Atomic.make false
let exit_hook = ref false

let write t s =
  let rec go off =
    if off < String.length s then
      match Unix.write_substring t.output s off (String.length s - off) with
      | n -> go (off + n)
      | exception Unix.Unix_error ((EINTR | EAGAIN), _, _) -> go off
      | exception Unix.Unix_error _ -> ()
  in
  go 0

let stop t =
  if not t.stopped then begin
    t.stopped <- true;
    active := List.filter (fun u -> u != t) !active;
    write t (Kitty.leave t.kitty ^ "\027[?25h\027[0m\027[?1049l");
    (try Unix.tcsetattr t.input TCSAFLUSH t.saved with Unix.Unix_error _ -> ());
    List.iter (fun (s, b) -> Sys.set_signal s b) t.handlers
  end

let die signal =
  List.iter stop !active;
  Sys.set_signal signal Signal_default;
  (* the runtime blocks the signal while its handler runs *)
  ignore (Unix.sigprocmask SIG_UNBLOCK [ signal ]);
  Unix.kill (Unix.getpid ()) signal;
  exit 1

let raw (a : Unix.terminal_io) =
  {
    a with
    c_icanon = false;
    c_echo = false;
    c_isig = false;
    c_ixon = false;
    c_icrnl = false;
    c_inlcr = false;
    c_igncr = false;
    c_istrip = false;
    c_brkint = false;
    c_vmin = 1;
    c_vtime = 0;
  }

let query_size t =
  write t "\0277\027[9999;9999H\027[6n\0278";
  t.size_deadline <- Some (Unix.gettimeofday () +. t.probe_timeout)

let start ?(input = Unix.stdin) ?(output = Unix.stdout) ?(kitty = Kitty.Auto) ?esc_timeout
    ?(probe_timeout = 0.2) () =
  let saved = Unix.tcgetattr input in
  let now = Unix.gettimeofday () in
  let k, bytes = Kitty.start kitty ~now ~timeout:probe_timeout () in
  let t =
    {
      input;
      output;
      saved;
      parser = Parser.create ?esc_timeout ();
      probe_timeout;
      kitty = k;
      size = None;
      size_deadline = None;
      eof = false;
      stopped = false;
      handlers = [];
    }
  in
  if not !exit_hook then begin
    exit_hook := true;
    at_exit (fun () -> List.iter stop !active)
  end;
  active := t :: !active;
  let handle s b = t.handlers <- (s, Sys.signal s b) :: t.handlers in
  List.iter
    (fun s -> handle s (Signal_handle (fun _ -> die s)))
    [ Sys.sigint; Sys.sigterm; Sys.sighup ];
  handle Sys.sigwinch (Signal_handle (fun _ -> Atomic.set winch true));
  (try Unix.tcsetattr input TCSADRAIN (raw saved)
   with e ->
     stop t;
     raise e);
  write t ("\027[?1049h" ^ bytes);
  query_size t;
  t

let run ?kitty ?esc_timeout ?probe_timeout f =
  let t = start ?kitty ?esc_timeout ?probe_timeout () in
  Fun.protect ~finally:(fun () -> stop t) (fun () -> f t)

let route t ~now events =
  List.filter_map
    (fun (e : Parser.event) ->
      match e with
      | Kitty_flags _ | Attributes _ ->
          let k, out = Kitty.feed t.kitty ~now e in
          t.kitty <- k;
          write t out;
          None
      | Cursor { row; column } ->
          t.size <- Some (row, column);
          t.size_deadline <- None;
          None
      | e -> Some e)
    events

let poll ?(timeout = 0.) t =
  let now = Unix.gettimeofday () in
  let deadlines =
    List.filter_map Fun.id [ Parser.deadline t.parser; Kitty.deadline t.kitty; t.size_deadline ]
  in
  let wait =
    List.fold_left
      (fun w d -> Float.min w (Float.max 0. (d -. now)))
      (Float.max 0. timeout) deadlines
  in
  let readable =
    if t.eof then false
    else
      match Unix.select [ t.input ] [] [] wait with
      | r, _, _ -> r <> []
      | exception Unix.Unix_error (EINTR, _, _) -> false
  in
  let now = Unix.gettimeofday () in
  let fed =
    if not readable then []
    else
      let buf = Bytes.create 4096 in
      match Unix.read t.input buf 0 (Bytes.length buf) with
      | 0 ->
          t.eof <- true;
          []
      | n -> Parser.feed t.parser ~now (Bytes.sub_string buf 0 n)
      | exception Unix.Unix_error ((EINTR | EAGAIN), _, _) -> []
      | exception Unix.Unix_error _ ->
          t.eof <- true;
          []
  in
  let keys = route t ~now (fed @ Parser.flush t.parser ~now) in
  let k, out = Kitty.tick t.kitty ~now in
  t.kitty <- k;
  write t out;
  (match t.size_deadline with Some d when now >= d -> t.size_deadline <- None | _ -> ());
  keys

let keys t = Kitty.keys t.kitty

let settle t =
  let acc = ref [] in
  while keys t = None && not t.eof do
    acc := List.rev_append (poll ~timeout:0.05 t) !acc
  done;
  List.rev !acc

let size t =
  match t.size with
  | Some s -> s
  | None -> (
      let env name = Option.bind (Sys.getenv_opt name) int_of_string_opt in
      match (env "LINES", env "COLUMNS") with Some r, Some c -> (r, c) | _ -> (24, 80))

let take_winch t =
  if Atomic.exchange winch false then begin
    query_size t;
    true
  end
  else false

let eof t = t.eof
