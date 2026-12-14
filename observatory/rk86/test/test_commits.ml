open Rk86_observe

let sample cycle ~dbin : Commits.sample =
  {
    cycle = Rk86_clock.of_int cycle;
    reset = Some false;
    a = Some 0x1234;
    dbin = Some dbin;
    wr_n = Some true;
    commit = Some false;
    write = None;
    addr = None;
    data = None;
    owner = None;
  }

let%expect_test "finish_stamps_from_last" =
  let t, _ = Commits.step Commits.init (sample 5 ~dbin:true) in
  let t, _ = Commits.step t (sample 6 ~dbin:true) in
  List.iter
    (fun last ->
      List.iter
        (function
          | Commits.Discarded d ->
              Printf.printf "last %d: discarded at %s since %s: %s\n" last
                (Rk86_clock.to_string d.cycle) (Rk86_clock.to_string d.since) d.why
          | _ -> ())
        (Commits.finish ~last:(Rk86_clock.of_int last) t))
    [ 6; 40 ];
  [%expect
    {|
    last 6: discarded at 6 since 5: end of the capture
    last 40: discarded at 40 since 5: end of the capture
    |}]
