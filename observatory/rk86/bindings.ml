(* A table of signals written by Vcd.wrap: cycle k's pre-edge values at the rising edge that ends it,
   so a master sample is taken after the rising edge. *)
let fixture =
  {
    Profile.name = "fixture";
    description = "The S1p trace fixture (observatory/test/rk86_fixture.ml) written by Vcd.wrap.";
    rule = I8080_trace.Manifest.After_rising;
    paths =
      {
        Roles.clock = "inputs.clock";
        tick = "outputs.obs_tick";
        rst_in = "outputs.obs_reset";
        a = "outputs.a";
        dout = "outputs.dout";
        dout_en = "outputs.dout_en";
        di = "outputs.obs_cpu_di";
        sync = "outputs.sync";
        dbin = "outputs.dbin";
        wr_n = "outputs.wr_n";
        wait = "outputs.wait_";
        hlda = "outputs.hlda";
        inte = "outputs.inte";
        ready = "outputs.obs_ready";
        hold = "outputs.obs_hold";
        int_req = "outputs.obs_int";
        acc = "outputs.acc";
        bc = "outputs.bc";
        de = "outputs.de";
        hl = "outputs.hl";
        sp = "outputs.sp";
        pc = "outputs.pc";
        wz = "outputs.wz";
        z = "outputs.z";
        s = "outputs.s";
        p = "outputs.p";
        c = "outputs.c";
        ac = "outputs.ac";
        bus_commit = "outputs.bus_commit";
        bus_write = "outputs.bus_write";
        bus_addr = "outputs.bus_addr";
        bus_data = "outputs.bus_data";
        bus_owner = "outputs.bus_owner";
      };
  }

(* what Vcd.wrap declares besides the circuit's ports *)
let vcd_wrap = ("inputs.reset", "Vcd.wrap's reset marker, not a port of the circuit")

let registry =
  [
    ( fixture,
      {
        I8080_trace.Registry_check.scopes = [ [ "inputs" ]; [ "outputs" ] ];
        unobserved = [ vcd_wrap; ("outputs.obs_row", "the fixture's own schedule counter") ];
      } );
  ]

let all = List.map fst registry

let find name =
  match List.find_opt (fun (b : Profile.binding) -> b.name = name) all with
  | Some b -> Ok b
  | None ->
      Error
        (Printf.sprintf "unknown binding %S (one of: %s)" name
           (String.concat ", " (List.map (fun (b : Profile.binding) -> b.name) all)))
