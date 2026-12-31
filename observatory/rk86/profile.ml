module M = I8080_trace.Manifest

let id = "rk86/1"

type binding = { name : string; description : string; rule : M.rule; paths : string Roles.t }

let path = String.split_on_char '.'

let probes b =
  Roles.to_list
    (Roles.map2
       (Roles.map2 Roles.port_names b.paths ~f:(fun name p -> (name, path p)))
       Roles.port_widths
       ~f:(fun (name, path) width -> { I8080_trace.Discover.name; path; width }))

(* every field is named: a new role has to be placed here too *)
let[@warning "+9"] cpu_manifest b =
  let {
    Roles.clock;
    tick;
    rst_in;
    a;
    dout;
    dout_en;
    di;
    sync;
    dbin;
    wr_n;
    wait;
    hlda;
    inte;
    ready;
    hold;
    int_req;
    acc;
    bc;
    de;
    hl;
    sp;
    pc;
    wz;
    z;
    s;
    p;
    c;
    ac;
    bus_commit = _;
    bus_write = _;
    bus_addr = _;
    bus_data = _;
    bus_owner = _;
    ppi_read = _;
    ppi_write = _;
    ppi_pa = _;
    ppi_pb = _;
    ppi_pc = _;
    hrq = _;
    dack = _;
    tc = _;
    drq = _;
    scan = _;
    scan_field = _;
    scan_row = _;
    scan_line = _;
    scan_column = _;
    scan_char = _;
    scan_attr = _;
    scan_vsp = _;
    scan_lten = _;
    scan_rvv = _;
    scan_hlgt = _;
    scan_cursor = _;
    fill_buf = _;
    fill_field = _;
    fill_row = _;
    frame = _;
    underrun = _;
    unsupported = _;
  } =
    b.paths
  in
  let w = Roles.port_widths in
  let signal kind ?valid name p width =
    { M.name; path = path p; width; kind; valid = Option.map path valid }
  in
  let pin = signal M.Pin and reg = signal M.Register in
  {
    M.id = b.name;
    profile = M.profile;
    description = b.description;
    clock = { M.path = path clock; rule = b.rule; enable = Some (path tick) };
    snapshot = M.Fetch_accepted;
    signals =
      [
        pin "a" a w.a;
        pin "do" dout w.dout ~valid:dout_en;
        pin "di" di w.di;
        pin "sync" sync w.sync;
        pin "dbin" dbin w.dbin;
        pin "wr_n" wr_n w.wr_n;
        pin "wait" wait w.wait;
        pin "hlda" hlda w.hlda;
        pin "inte" inte w.inte;
        pin "ready" ready w.ready;
        pin "hold" hold w.hold;
        pin "int" int_req w.int_req;
        pin "reset" rst_in w.rst_in;
        reg "acc" acc w.acc;
        reg "bc" bc w.bc;
        reg "de" de w.de;
        reg "hl" hl w.hl;
        reg "sp" sp w.sp;
        reg "pc" pc w.pc;
        reg "wz" wz w.wz;
        reg "z" z w.z;
        reg "s" s w.s;
        reg "p" p w.p;
        reg "c" c w.c;
        reg "ac" ac w.ac;
      ];
    trace = None;
    export_version = None;
  }
