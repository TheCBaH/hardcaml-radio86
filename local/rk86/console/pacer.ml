module Clock = Rk86_clock

type speed = Real | Times of int | Max

let clock_hz = 16_000_000
let min_slice = 1_000
let max_slice = 4_000_000
let window_ms = 500.
let speed_to_string = function Real -> "100%" | Times n -> "x" ^ string_of_int n | Max -> "max"
let next = function Real -> Times 2 | Times n when n < 4 -> Times 4 | Times _ -> Max | Max -> Real
let factor = function Real -> 1 | Times n -> max 1 n | Max -> 0

let monotonic () =
  let last = ref 0. in
  fun () ->
    last := Float.max !last (Unix.gettimeofday () *. 1000.);
    !last

type t = {
  now : unit -> float;
  sleep : float -> unit;
  budget_ms : float;
  mutable speed : speed;
  mutable base_ms : float;  (** the wall time of the deadline's origin *)
  mutable base_cycle : Clock.t;
  mutable cps : float;  (** the smoothed throughput, in clocks a second; 0 before a sample *)
  mutable slice : int;
  mutable w_ms : float;
  mutable w_cycle : Clock.t;
  mutable percent : int;
}

(* a long run at speed passes an int of 32 bits *)
let since cycle base = Int64.to_float (Clock.to_int64 (Clock.delta cycle base))
let slice_of clocks = int_of_float (Float.min clocks (float_of_int max_slice))

let cap t =
  match factor t.speed with
  | 0 -> max_slice
  | n -> slice_of (float_of_int (clock_hz * n) *. t.budget_ms /. 1000.)

let retarget t =
  let by_throughput = if t.cps = 0. then max_slice else slice_of (t.cps *. t.budget_ms /. 1000.) in
  t.slice <- max min_slice (min max_slice (min (cap t) by_throughput))

let create ?now ?(sleep = fun ms -> Unix.sleepf (ms /. 1000.)) ?(budget_ms = 10.) ?(speed = Real)
    ~cycle () =
  let now = match now with Some f -> f | None -> monotonic () in
  let n = now () in
  let t =
    {
      now;
      sleep;
      budget_ms;
      speed;
      base_ms = n;
      base_cycle = cycle;
      cps = 0.;
      slice = 0;
      w_ms = n;
      w_cycle = cycle;
      percent = 100;
    }
  in
  retarget t;
  t

let speed t = t.speed
let slice t = t.slice
let percent t = t.percent

let set_speed t ~cycle speed =
  let n = t.now () in
  t.speed <- speed;
  t.base_ms <- n;
  t.base_cycle <- cycle;
  t.w_ms <- n;
  t.w_cycle <- cycle;
  retarget t

let sample t ~clocks ~ms =
  if ms > 0. && clocks * 2 >= t.slice then begin
    let cps = float_of_int clocks *. 1000. /. ms in
    t.cps <- (if t.cps = 0. then cps else ((3. *. t.cps) +. cps) /. 4.)
  end

let pace t ~cycle ~n =
  match factor t.speed with
  | 0 ->
      t.base_ms <- n;
      t.base_cycle <- cycle
  | f ->
      let deadline =
        t.base_ms +. (since cycle t.base_cycle *. 1000. /. float_of_int (clock_hz * f))
      in
      if deadline -. n > 0.2 then t.sleep (deadline -. n)
      else if n -. deadline > t.budget_ms then begin
        t.base_ms <- n;
        t.base_cycle <- cycle
      end

let after_round t ~cycle ~clocks ~ms =
  sample t ~clocks ~ms;
  retarget t;
  pace t ~cycle ~n:(t.now ());
  let n = t.now () in
  if n -. t.w_ms >= window_ms then begin
    let machine_ms = since cycle t.w_cycle *. 1000. /. float_of_int clock_hz in
    t.percent <- int_of_float (Float.round (100. *. machine_ms /. (n -. t.w_ms)));
    t.w_ms <- n;
    t.w_cycle <- cycle
  end

let label t =
  match t.speed with
  | Real -> Printf.sprintf "%d%%" t.percent
  | s -> Printf.sprintf "%d%% %s" t.percent (speed_to_string s)
