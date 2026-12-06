(* [--report-rss]: the peak resident set of this process, printed as it exits *)
open Cmdliner

let arg =
  let report () =
    let peak =
      try
        In_channel.with_open_text "/proc/self/status" In_channel.input_all
        |> String.split_on_char '\n'
        |> List.find_map (fun l ->
            match String.split_on_char ':' l with
            | [ "VmHWM"; v ] -> Some (String.trim v)
            | _ -> None)
      with Sys_error _ -> None
    in
    Printf.eprintf "peak rss %s\n%!" (Option.value peak ~default:"unknown")
  in
  Term.(
    const (fun wanted -> if wanted then at_exit report)
    $ Arg.(value & flag & info [ "report-rss" ] ~doc:"Print the peak resident set on exit."))
