(* Watched fetches on the boot of the monitor. *)
module Observe = Rk86_observe.Observe
module Events = Rk86_observe.Events
module Commits = Rk86_observe.Commits
module Sim = Rk86.Sim

let%expect_test "watch_set" =
  List.iter (Printf.printf "%04x\n") Observe.Watch.monitor;
  [%expect {|
    fe63
    fe6a
    fe51
    f9aa
    fcba
    |}]

let boot ?watch () =
  fst
    (Rk86_live.Rig.observe ?watch ~init:[]
       ~f:(fun acc e -> e :: acc)
       (fun t -> Rk86.Scenario.boot ~passes:1 t))
  |> List.rev

let fetches l =
  List.filter_map
    (function Events.Fetch f -> Some (Rk86_clock.to_int f.cycle, f.addr) | _ -> None)
    l

let%expect_test "first_fetch" =
  let events = boot ~watch:Observe.Watch.monitor () in
  let release = Sim.reset_clocks in
  let found = fetches events in
  let cycle, _ = List.find (fun (_, a) -> a = 0xfe63) found in
  Printf.printf "%d fetches, all watched %b, none before release %b\n" (List.length found)
    (List.for_all (fun (_, a) -> List.mem a Observe.Watch.monitor) found)
    (List.for_all (fun (c, _) -> c >= release) found);
  (* the T-state that ends in [cycle] is the CPU clock after the release, counting from 1 *)
  let clocks = cycle - release + 1 in
  Printf.printf "CPU clock %d, remainder %d\n" (clocks / Rk86.Top.cpu_divide)
    (clocks mod Rk86.Top.cpu_divide);
  [%expect
    {|
    18 fetches, all watched true, none before release true
    CPU clock 217494, remainder 0
    |}]

let%expect_test "fetch_event_formats" =
  let e = Events.Fetch { cycle = Rk86_clock.of_int 1964; addr = 0xfe63 } in
  Option.iter print_endline (Events.to_json e);
  Option.iter print_endline (Events.to_text e);
  [%expect {|
    {"ev":"fetch","cycle":1964,"addr":"0xfe63"}
    @1964 fetch fe63
    |}]

let%expect_test "no_watch_no_fetch" =
  Printf.printf "%d\n" (List.length (fetches (boot ())));
  [%expect {| 0 |}]
