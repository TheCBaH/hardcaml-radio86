(* [Core] with its system controller ({!Sysctl}): the bus a Radio-86RK attaches its memory and devices
   to. The core's ports keep their names, so a waveform of [System] binds the same manifest. *)
module I = Core.I

module O = struct
  type 'a t = { core : 'a Core.O.t; sys : 'a Sysctl.O.t } [@@deriving hardcaml]
end

let create (i : _ I.t) =
  let core = Core.create i in
  let sys =
    Sysctl.create ~clock:i.clock ~tick:i.tick ~rst_in:i.rst_in ~sync:core.sync ~dbin:core.dbin
      ~wr_n:core.wr_n ~hlda:core.hlda ~d:core.dout
  in
  { O.core; sys }
