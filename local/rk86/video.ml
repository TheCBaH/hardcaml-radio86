(* The RK86's video circuit behind the 8275: the font ROM, addressed by the character and the low
   three lines of the line counter, and a shift register of one dot a bit, loaded as the character
   clock leaves a position, so the dots lag the raster by one character. The font's bits are dots
   inverted. VSP blanks the character, LTEN lights it (over VSP) and RVV inverts it (after both);
   HLGT is a signal beside the dot. A dot is two master clocks. *)
open Hardcaml
open Signal

module I = struct
  type 'a t = {
    clock : 'a;
    rst_in : 'a;
    tick : 'a;  (** the CRTC's character clock *)
    scan : 'a Crtc.Scan.t;
    lc : 'a; [@bits 4]
    hrtc : 'a;
    vrtc : 'a;
  }
  [@@deriving hardcaml]
end

(** [hlgt], [hrtc], [vrtc] and [active] are of the character whose dots are out. *)
module O = struct
  type 'a t = {
    dot : 'a;  (** 1: lit *)
    dot_ce : 'a;  (** one master clock of each dot *)
    hlgt : 'a;
    hrtc : 'a;
    vrtc : 'a;
    active : 'a;  (** a displayed position *)
  }
  [@@deriving hardcaml]
end

let dots = 6

(** [font_loader] makes the font a memory that it writes, as {!Rom.create_loadable} has it. *)
let create ?font_loader (i : t I.t) =
  let spec = Reg_spec.create ~clock:i.clock ~clear:i.rst_in () in
  let s = i.scan in
  let addr = s.char @: i.lc.:[2, 0] in
  let font =
    match font_loader with
    | None -> Rom.create ~clock:i.clock ~contents:Roms.font ~rd:vdd ~addr
    | Some loader -> Rom.create_loadable ~font:true ~clock:i.clock ~loader ~rd:vdd ~addr
  in
  let shown = mux2 s.vsp (zero dots) ~:(font.:[dots - 1, 0]) in
  let lined = mux2 s.lten (ones dots) shown in
  let cell = lined ^: repeat s.rvv dots in
  (* the second clock of each dot *)
  let second = reg_fb spec ~width:1 ~f:(fun p -> mux2 i.tick gnd ~:p) in
  let second = second -- "dot_phase" in
  let shift =
    reg_fb spec ~width:dots ~f:(fun r -> mux2 i.tick cell (mux2 second (r.:[dots - 2, 0] @: gnd) r))
  in
  let shift = shift -- "dot_shift" in
  let held x = reg spec ~enable:i.tick x in
  {
    O.dot = msb shift;
    dot_ce = second;
    hlgt = held s.hlgt;
    hrtc = held i.hrtc;
    vrtc = held i.vrtc;
    active = held s.strobe;
  }
