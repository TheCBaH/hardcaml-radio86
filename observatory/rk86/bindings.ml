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
        ppi_read = "outputs.obs_ppi_read";
        ppi_write = "outputs.obs_ppi_write";
        ppi_pa = "outputs.obs_ppi_pa";
        ppi_pb = "outputs.obs_ppi_pb";
        ppi_pc = "outputs.obs_ppi_pc";
        hrq = "outputs.obs_hrq";
        dack = "outputs.obs_dack";
        tc = "outputs.obs_tc";
        drq = "outputs.obs_drq";
        scan = "outputs.obs_scan_strobe";
        scan_field = "outputs.obs_scan_field";
        scan_row = "outputs.obs_scan_row";
        scan_line = "outputs.obs_scan_line";
        scan_column = "outputs.obs_scan_column";
        scan_char = "outputs.obs_scan_char";
        scan_attr = "outputs.obs_scan_attr";
        scan_vsp = "outputs.obs_scan_vsp";
        scan_lten = "outputs.obs_scan_lten";
        scan_rvv = "outputs.obs_scan_rvv";
        scan_hlgt = "outputs.obs_scan_hlgt";
        scan_cursor = "outputs.obs_scan_cursor";
        fill_buf = "outputs.obs_fill_buf";
        fill_field = "outputs.obs_fill_field";
        fill_row = "outputs.obs_fill_row";
        frame = "outputs.obs_frame";
        underrun = "outputs.obs_underrun";
      };
  }

(* The machine's simulation build in Cyclesim (rk86_run run, Rk86.Sim), written by Vcd.wrap. *)
let top =
  {
    Profile.name = "top";
    description = "The machine (Rk86.Top) in Cyclesim, written by Vcd.wrap.";
    rule = I8080_trace.Manifest.After_rising;
    paths =
      {
        Roles.clock = "inputs.clock";
        tick = "outputs.obs_tick";
        rst_in = "inputs.rst_in";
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
        ppi_read = "outputs.obs_ppi_read";
        ppi_write = "outputs.obs_ppi_write";
        ppi_pa = "outputs.obs_ppi_pa";
        ppi_pb = "outputs.obs_ppi_pb";
        ppi_pc = "outputs.obs_ppi_pc";
        hrq = "outputs.obs_hrq";
        dack = "outputs.obs_dack";
        tc = "outputs.obs_tc";
        drq = "outputs.obs_drq";
        scan = "outputs.obs_scan_strobe";
        scan_field = "outputs.obs_scan_field";
        scan_row = "outputs.obs_scan_row";
        scan_line = "outputs.obs_scan_line";
        scan_column = "outputs.obs_scan_column";
        scan_char = "outputs.obs_scan_char";
        scan_attr = "outputs.obs_scan_attr";
        scan_vsp = "outputs.obs_scan_vsp";
        scan_lten = "outputs.obs_scan_lten";
        scan_rvv = "outputs.obs_scan_rvv";
        scan_hlgt = "outputs.obs_scan_hlgt";
        scan_cursor = "outputs.obs_scan_cursor";
        fill_buf = "outputs.obs_fill_buf";
        fill_field = "outputs.obs_fill_field";
        fill_row = "outputs.obs_fill_row";
        frame = "outputs.obs_frame";
        underrun = "outputs.obs_underrun";
      };
  }

(* The same top as Verilator builds it, dumped by local/verilog/rk86_bench_main.cpp before the rising
   edge of a master clock and after it: a sample is taken before the edge. *)
let top_verilator =
  {
    Profile.name = "top-verilator";
    description = "The machine (Rk86.Top) as Verilog under Verilator, with its bench.";
    rule = I8080_trace.Manifest.Before_rising;
    paths =
      {
        Roles.clock = "TOP.clock";
        tick = "TOP.obs_tick";
        rst_in = "TOP.rst_in";
        a = "TOP.a";
        dout = "TOP.dout";
        dout_en = "TOP.dout_en";
        di = "TOP.obs_cpu_di";
        sync = "TOP.sync";
        dbin = "TOP.dbin";
        wr_n = "TOP.wr_n";
        wait = "TOP.wait_";
        hlda = "TOP.hlda";
        inte = "TOP.inte";
        ready = "TOP.obs_ready";
        hold = "TOP.obs_hold";
        int_req = "TOP.obs_int";
        acc = "TOP.acc";
        bc = "TOP.bc";
        de = "TOP.de";
        hl = "TOP.hl";
        sp = "TOP.sp";
        pc = "TOP.pc";
        wz = "TOP.wz";
        z = "TOP.z";
        s = "TOP.s";
        p = "TOP.p";
        c = "TOP.c";
        ac = "TOP.ac";
        bus_commit = "TOP.bus_commit";
        bus_write = "TOP.bus_write";
        bus_addr = "TOP.bus_addr";
        bus_data = "TOP.bus_data";
        bus_owner = "TOP.bus_owner";
        ppi_read = "TOP.obs_ppi_read";
        ppi_write = "TOP.obs_ppi_write";
        ppi_pa = "TOP.obs_ppi_pa";
        ppi_pb = "TOP.obs_ppi_pb";
        ppi_pc = "TOP.obs_ppi_pc";
        hrq = "TOP.obs_hrq";
        dack = "TOP.obs_dack";
        tc = "TOP.obs_tc";
        drq = "TOP.obs_drq";
        scan = "TOP.obs_scan_strobe";
        scan_field = "TOP.obs_scan_field";
        scan_row = "TOP.obs_scan_row";
        scan_line = "TOP.obs_scan_line";
        scan_column = "TOP.obs_scan_column";
        scan_char = "TOP.obs_scan_char";
        scan_attr = "TOP.obs_scan_attr";
        scan_vsp = "TOP.obs_scan_vsp";
        scan_lten = "TOP.obs_scan_lten";
        scan_rvv = "TOP.obs_scan_rvv";
        scan_hlgt = "TOP.obs_scan_hlgt";
        scan_cursor = "TOP.obs_scan_cursor";
        fill_buf = "TOP.obs_fill_buf";
        fill_field = "TOP.obs_fill_field";
        fill_row = "TOP.obs_fill_row";
        frame = "TOP.obs_frame";
        underrun = "TOP.obs_underrun";
      };
  }

let master = "the bench's second master; its transfers are in the commit record"
let drq = "a bench's request of channel 2, beside the CRTC's, which is bound as obs_drq"
let loader = "the RAM loader of the simulation build, idle in a capture"
let keyboard = "the keys held down; the program sees them on PPI 1's pins ppi_pb and ppi_pc"
let tape_in = "the tape input; the program sees it as bit 4 of PPI 1's port C"
let speaker = "the speaker: INTE, bound as inte"
let tape_out = "the tape output: bit 0 of PPI 1's port C, bound as ppi_pc"
let video = "the video circuit's dots and syncs; the scan roles observe what the CRTC shows"

let top_unobserved =
  [
    ("inputs.ready", "READY as driven; observed as outputs.obs_ready");
    ("inputs.hold", "the bench's HOLD; outputs.obs_hold has the DMA controller's too");
    ("inputs.drq", drq);
    ("inputs.owner_dma", master);
    ("inputs.dma_a", master);
    ("inputs.dma_dout", master);
    ("inputs.dma_read", master);
    ("inputs.dma_write", master);
    ("inputs.dma_xfer", master);
    ("inputs.keys", keyboard);
    ("inputs.modifiers", keyboard);
    ("inputs.tape_in", tape_in);
    ("inputs.load_en", loader);
    ("inputs.load_addr", loader);
    ("inputs.load_data", loader);
    ("outputs.speaker", speaker);
    ("outputs.tape_out", tape_out);
    ("outputs.video_dot", video);
    ("outputs.video_dot_ce", video);
    ("outputs.video_hlgt", video);
    ("outputs.video_hrtc", video);
    ("outputs.video_vrtc", video);
    ("outputs.video_active", video);
    ("outputs.obs_shadow", "the reset shadow, a probe of the tests");
    ("outputs.unsupported", "a peripheral debug strobe that no model reads yet");
  ]

let top_verilator_unobserved =
  [
    ("TOP.ready", "READY as driven; observed as TOP.obs_ready");
    ("TOP.hold", "the bench's HOLD; TOP.obs_hold has the DMA controller's too");
    ("TOP.drq", drq);
    ("TOP.owner_dma", master);
    ("TOP.dma_a", master);
    ("TOP.dma_dout", master);
    ("TOP.dma_read", master);
    ("TOP.dma_write", master);
    ("TOP.dma_xfer", master);
    ("TOP.keys", keyboard);
    ("TOP.modifiers", keyboard);
    ("TOP.tape_in", tape_in);
    ("TOP.load_en", loader);
    ("TOP.load_addr", loader);
    ("TOP.load_data", loader);
    ("TOP.speaker", speaker);
    ("TOP.tape_out", tape_out);
    ("TOP.video_dot", video);
    ("TOP.video_dot_ce", video);
    ("TOP.video_hlgt", video);
    ("TOP.video_hrtc", video);
    ("TOP.video_vrtc", video);
    ("TOP.video_active", video);
    ("TOP.obs_shadow", "the reset shadow, a probe of the tests");
    ("TOP.unsupported", "a peripheral debug strobe that no model reads yet");
  ]

(* what Vcd.wrap declares besides the circuit's ports *)
let vcd_wrap = ("inputs.reset", "Vcd.wrap's reset marker, not a port of the circuit")

let registry =
  [
    ( fixture,
      {
        I8080_trace.Registry_check.scopes = [ [ "inputs" ]; [ "outputs" ] ];
        unobserved = [ vcd_wrap; ("outputs.obs_row", "the fixture's own schedule counter") ];
      } );
    ( top,
      {
        I8080_trace.Registry_check.scopes = [ [ "inputs" ]; [ "outputs" ] ];
        unobserved = vcd_wrap :: top_unobserved;
      } );
    ( top_verilator,
      { I8080_trace.Registry_check.scopes = [ [ "TOP" ] ]; unobserved = top_verilator_unobserved }
    );
  ]

let all = List.map fst registry

let find name =
  match List.find_opt (fun (b : Profile.binding) -> b.name = name) all with
  | Some b -> Ok b
  | None ->
      Error
        (Printf.sprintf "unknown binding %S (one of: %s)" name
           (String.concat ", " (List.map (fun (b : Profile.binding) -> b.name) all)))
