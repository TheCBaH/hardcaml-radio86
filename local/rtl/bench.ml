(* A Verilog bench around the emitted [i8080_system] for long runs, where Cyclesim is too slow: 64 KiB of
   RAM on the system strobes, the K5 shim behind the release's boot preamble, the console on port 01, and a
   stop at OUT FF or HLT. It does what [Harness.run] does for [i8080_rtl_run com] and counts T-states
   the same way, so the two can be compared on a short program. READY is high, HOLD and INT are low.
   With EXTERNAL_CLOCK defined the clock is a port (a C++ main toggles it, which Verilator runs several
   times faster than a delay); without, the bench clocks itself. *)

let shim =
  let m = Harness.new_memory () in
  Harness.load_shim m;
  List.filter_map
    (fun a -> if Bytes.get m a = '\000' then None else Some (a, Char.code (Bytes.get m a)))
    (List.init 0x10000 Fun.id)

let verilog =
  let b = Buffer.create 4096 in
  let p fmt = Printf.bprintf b fmt in
  let boot = Harness.com_boot in
  let n = String.length boot.code in
  p
    {|`ifdef EXTERNAL_CLOCK
module i8080_bench (input clock);
`else
module i8080_bench;
  reg clock = 0;
  always #1 clock = ~clock;
`endif
  reg [2:0] held = 0;
  wire rst_in = held != 4;
  wire [15:0] a;
  wire [7:0] dout;
  wire sync, wait_, memw_n, ior_n, iow_n, halt_ack;
  reg [7:0] mem [0:65535];
  reg [7:0] saved [0:%d];
  reg booting = 1, started = 0;
  reg [63:0] n = 0, max_tstates = 0;
  reg [1023:0] file;
  integer fd, len, k;
  // an IN reads ff; everything else that is read comes from memory
  wire [7:0] di = !ior_n ? 8'hff : mem[a];
  /* verilator lint_off PINMISSING */
  i8080_system dut (.clock(clock), .tick(1'b1), .rst_in(rst_in), .ready(1'b1), .hold(1'b0),
    .int_req(1'b0), .di(di), .a(a), .dout(dout), .sync(sync), .wait_(wait_), .memw_n(memw_n),
    .ior_n(ior_n), .iow_n(iow_n), .halt_ack(halt_ack));
  /* verilator lint_on PINMISSING */
  task finish(input [8*8-1:0] why);
    begin
      $display("\nstop %%0s, tstates %%0d", why, n + 1);
      $finish;
    end
  endtask
  initial begin
    for (k = 0; k < 65536; k = k + 1) mem[k] = 0;
|}
    (n - 1);
  List.iter (fun (a, v) -> p "    mem[16'h%04x] = 8'h%02x;\n" a v) shim;
  p
    {|    if (!$value$plusargs("com=%%s", file)) begin $display("bench: +com=<file> is needed"); $finish; end
    fd = $fopen(file, "rb");
    if (fd == 0) begin $display("bench: cannot open the program"); $finish; end
    len = $fread(mem, fd, 16'h0100);
    $fclose(fd);
    if (!$value$plusargs("max_tstates=%%d", max_tstates)) max_tstates = 0;
    // the boot preamble runs over the shim's first bytes until the first fetch at %04x
    for (k = 0; k < %d; k = k + 1) saved[k] = mem[k];
|}
    boot.pc n;
  String.iteri (fun i c -> p "    mem[%d] = 8'h%02x;\n" i (Char.code c)) boot.code;
  p
    {|  end
  always @(posedge clock) begin
    if (rst_in) held <= held + 1;
    if (sync) begin
      if (booting && dout == 8'ha2 && a == 16'h%04x) begin
        for (k = 0; k < %d; k = k + 1) mem[k] = saved[k];
        booting <= 0;
        started <= 1;
        n <= 1;
      end
    end
    if (started && !(sync && booting)) n <= n + 1;
    if (!iow_n) begin
      if (a[7:0] == 8'h01) $write("%%c", dout);
      if (a[7:0] == 8'hff) finish("port ff");
    end
    if (!memw_n) mem[a] <= dout;
    if (halt_ack && wait_) finish("hlt");
    if (max_tstates != 0 && n >= max_tstates) finish("budget");
  end
endmodule
|}
    boot.pc n;
  Buffer.contents b
