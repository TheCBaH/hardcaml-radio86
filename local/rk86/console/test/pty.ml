(* A pseudo-terminal: the test plays the terminal on the master side. *)
external open_master : unit -> Unix.file_descr * string = "rk86_pty_open"

type t = { master : Unix.file_descr; slave : Unix.file_descr }

let create () =
  let master, name = open_master () in
  let slave = Unix.openfile name [ O_RDWR; O_NOCTTY ] 0 in
  { master; slave }

let close t =
  Unix.close t.master;
  Unix.close t.slave

let send t s = ignore (Unix.write_substring t.master s 0 (String.length s))

(* what the program wrote since the last call, waiting up to [wait] for the first byte *)
let drain ?(wait = 0.05) t =
  let buf = Bytes.create 4096 and out = Buffer.create 64 in
  let rec go wait =
    match Unix.select [ t.master ] [] [] wait with
    | [], _, _ -> ()
    | _ -> (
        match Unix.read t.master buf 0 (Bytes.length buf) with
        | 0 -> ()
        | n ->
            Buffer.add_subbytes out buf 0 n;
            go 0.01
        | exception Unix.Unix_error (EIO, _, _) -> ())
  in
  go wait;
  Buffer.contents out

let attrs t = Unix.tcgetattr t.slave

let cooked t =
  let a = attrs t in
  a.c_icanon && a.c_echo && a.c_isig
