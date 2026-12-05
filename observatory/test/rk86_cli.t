A compiled binding is selected by name:

  $ ./rk86_fixture_vcd.exe fixture.vcd
  $ rk86_observe check --binding fixture --trace fixture.vcd
  fixture.vcd: every role of fixture is in the trace
  $ rk86_observe observe --binding fixture --trace fixture.vcd --export bundle --print
  @0 bus-reset epoch=0
  @3 reset epoch=0 at=0
  @11 commit r a=0000 d=77 cpu epoch=0
  @7-15 xfer fetch       a=0000 d=77 T1-3 waits=0
  @31 commit w a=2000 d=2a cpu epoch=0
  @23-31 xfer mem_write   a=2000 d=2a T5-7 waits=0
  @39 commit r a=0001 d=00 cpu epoch=0
  @35-43 xfer fetch       a=0001 d=00 T8-10 waits=0
  @7-31 instr #0 0000: mov m, a [77] T1-7 7T pc:0000->0001
  @35-43 instr #1 0001: nop [00] T8-10 3T regs=unobserved INCOMPLETE: end of the capture
  @47 end tstates=12 first_t1=1
  48 master cycles, 12 T-states
  $ rk86_observe replay bundle
  bundle: replay is byte exact

An export's manifest is an external binding:

  $ rk86_observe observe --manifest bundle/manifest.json --trace fixture.vcd --text again.txt
  48 master cycles, 12 T-states
  $ cmp again.txt bundle/events.txt
  $ rk86_observe check --binding top --trace fixture.vcd
  rk86_observe: unknown binding "top" (one of: fixture, top-min,
                top-min-verilator)
  [124]
  $ rk86_observe check --trace fixture.vcd
  Usage: rk86_observe check [--help] [--binding=NAME] [--manifest=FILE]
         --trace=FST [OPTION]…
  rk86_observe: exactly one of --binding and --manifest is needed
  [124]
