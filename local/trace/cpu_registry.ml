let strobe n = ("outputs." ^ n, "a strobe of Sysctl; the profile reads the CPU pins")
let sequencer n = ("outputs." ^ n, "the core's sequencer, outside the CPU profile")

let ports =
  {
    I8080_trace.Registry_check.scopes = [ [ "inputs" ]; [ "outputs" ] ];
    unobserved =
      [
        ("inputs.reset", "Vcd.wrap's reset marker, not a port of the circuit");
        ("inputs.tick", "the CPU tick enable, observed as outputs.sample");
        sequencer "tstate";
        sequencer "cycle";
        sequencer "accept";
        sequencer "opcode";
        strobe "memr_n";
        strobe "memw_n";
        strobe "ior_n";
        strobe "iow_n";
        strobe "inta_n";
        strobe "m1";
        strobe "stack_cyc";
        strobe "halt_ack";
        strobe "bus_en";
      ];
  }
