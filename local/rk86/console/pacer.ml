module Clock = Rk86_clock

type speed = Real | Times of int | Max

let clock_hz = 16_000_000
let min_slice = 1_000
let max_slice = 4_000_000
let window_ns = 500_000_000
let speed_to_string = function Real -> "100%" | Times n -> "x" ^ string_of_int n | Max -> "max"
let next = function Real -> Times 2 | Times n when n < 4 -> Times 4 | Times _ -> Max | Max -> Real
let factor = function Real -> 1 | Times n -> max 1 n | Max -> 0

let monotonic () =
  let last = ref 0 in
  fun () ->
    last := max !last (int_of_float (Unix.gettimeofday () *. 1e9));
    !last

type t = {
  now : unit -> int;
  sleep : int -> unit;
  budget_ns : int;
  mutable speed : speed;
  mutable base_ns : int;  (** the wall time of the deadline's origin *)
  mutable base_cycle : Clock.t;
  mutable cps : int;  (** the smoothed throughput, in clocks a second; 0 before a sample *)
  mutable slice : int;
  mutable w_ns : int;
  mutable w_cycle : Clock.t;
  mutable percent : int;
}

(* wall nanoseconds that [clocks] take at [hz]; split to stay clear of overflow *)
let ns_of_clocks clocks hz = (clocks / hz * 1_000_000_000) + (clocks mod hz * 1_000_000_000 / hz)

let cap t =
  match factor t.speed with
  | 0 -> max_slice
  | n -> clock_hz * n / 1000 * (t.budget_ns / 1_000) / 1000

let retarget t =
  let by_throughput = if t.cps = 0 then max_slice else t.cps / 1000 * (t.budget_ns / 1000) / 1000 in
  t.slice <- max min_slice (min max_slice (min (cap t) by_throughput))

let create ?now ?(sleep = fun ns -> Unix.sleepf (float_of_int ns /. 1e9)) ?(budget_ns = 10_000_000)
    ?(speed = Real) ~cycle () =
  let now = match now with Some f -> f | None -> monotonic () in
  let n = now () in
  let t =
    {
      now;
      sleep;
      budget_ns;
      speed;
      base_ns = n;
      base_cycle = cycle;
      cps = 0;
      slice = 0;
      w_ns = n;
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
  t.base_ns <- n;
  t.base_cycle <- cycle;
  t.w_ns <- n;
  t.w_cycle <- cycle;
  retarget t

let sample t ~clocks ~ns =
  if ns > 0 && clocks * 2 >= t.slice then begin
    let cps = clocks * 1_000_000 / ns * 1000 in
    t.cps <- (if t.cps = 0 then cps else ((3 * t.cps) + cps) / 4)
  end

let pace t ~cycle ~n =
  match factor t.speed with
  | 0 ->
      t.base_ns <- n;
      t.base_cycle <- cycle
  | f ->
      let deadline = t.base_ns + ns_of_clocks (Clock.diff cycle t.base_cycle) (clock_hz * f) in
      if deadline - n > 200_000 then t.sleep (deadline - n)
      else if n - deadline > t.budget_ns then begin
        t.base_ns <- n;
        t.base_cycle <- cycle
      end

let after_round t ~cycle ~clocks ~ns =
  sample t ~clocks ~ns;
  retarget t;
  pace t ~cycle ~n:(t.now ());
  let n = t.now () in
  if n - t.w_ns >= window_ns then begin
    t.percent <- Clock.diff cycle t.w_cycle * 6250 / (n - t.w_ns);
    t.w_ns <- n;
    t.w_cycle <- cycle
  end

let label t =
  match t.speed with
  | Real -> Printf.sprintf "%d%%" t.percent
  | s -> Printf.sprintf "%d%% %s" t.percent (speed_to_string s)
