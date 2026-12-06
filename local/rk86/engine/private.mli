(** Keeps what a native backend builds and prints out of the process's streams: its files go under
    the private output tree, and its output into a private log. *)

val tmpdir_refusal : string
(** The one message to print when {!check_tmpdir} fails: it names the launcher and no path. *)

val check_tmpdir : private_tree:string -> (string, string) result
(** [TMPDIR] as the process started with it: set, absolute, without [..], an existing directory,
    and [<private_tree>/tmp] or below it. [Ok] is the directory; [Error] is {!tmpdir_refusal}. *)

exception Failed of string
(** A backend failed; the argument is the log holding the details. *)

val failure_line : string -> string
(** What to print for [Failed log]: ["engine failed; see <log>"]. *)

val diagnose : log:string -> exn -> unit
(** Appends the full text of the exception to [log]. *)

val with_captured_output : log:string -> (unit -> 'a) -> 'a
(** Runs the function with file descriptors 1 and 2 appended to [log], also for the child processes
    it starts. An exception is {!diagnose}d and re-raised as {!Failed} [log], after the descriptors
    are restored. *)

val log : string -> string
(** [<TMPDIR>/<name>.log], which {!check_tmpdir} has put inside the private tree. *)
