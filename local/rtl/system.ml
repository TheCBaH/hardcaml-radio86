(* [Core] with its system controller ({!Sysctl}): the bus a Radio-86RK attaches its memory and devices
   to. The core's ports keep their names, so a waveform of [System] binds the same manifest. *)
module I = Core.I

module O = struct
  type 'a t = { core : 'a Core.O.t; sys : 'a Sysctl.O.t } [@@deriving hardcaml]
end

let create (i : _ I.t) =
  let core = Core.create i in
  let sys =
    let p = core.pins in
    Sysctl.create ~clock:i.clock ~tick:i.tick ~rst_in:i.rst_in ~sync:p.sync ~dbin:p.dbin
      ~wr_n:p.wr_n ~hlda:p.hlda ~d:p.dout
  in
  { O.core; sys }
