What run and com report without a pin trace: the result lines, the --io-out file, the console.

Two memory writes, two OUTs to port 01 and one to the stop port 20 (MVI/STA/OUT, then HLT):

  $ echo "3e 48 32 00 30 d3 01 3e 69 32 01 30 d3 01 d3 20 76" > prog.hex
  $ printf 'reset 0 @4\n' > run.stim
  $ i8080_rtl_run run --hex --image prog.hex --stim run.stim --stop-port 0x20 --io-out run.io
  tstates 70
  stop port 20
  write 48@3000 at sample 24
  write 69@3001 at sample 54
  $ cat run.io
  01 48
  01 69
  20 69

Without the stop port the run ends at HLT; a budget may cut it after the first write:

  $ i8080_rtl_run run --hex --image prog.hex --stim run.stim --io-out hlt.io
  tstates 77
  stop hlt
  write 48@3000 at sample 24
  write 69@3001 at sample 54
  $ cat hlt.io
  01 48
  01 69
  20 69
  $ i8080_rtl_run run --hex --image prog.hex --stim run.stim --max-tstates 30 --io-out cut.io
  tstates none (the run did not halt)
  stop budget
  write 48@3000 at sample 24
  $ cat cut.io

A .COM that prints a string and a character through the BDOS shim and jumps to 0:

  $ echo "0e 09 11 12 01 cd 05 00 0e 02 1e 21 cd 05 00 c3 00 00 48 65 6c 6c 6f 24" > hello.hex
  $ i8080_rtl_run com --hex hello.hex --io-out com.io
  Hello!stop port ff, tstates 436, 4 writes, 7 OUTs
  $ cat com.io
  01 48
  01 65
  01 6c
  01 6c
  01 6f
  01 21
  ff 21

A run out of budget still reports what it did, and fails:

  $ i8080_rtl_run com --hex hello.hex --max-tstates 400 --io-out short.io
  Hellostop budget, tstates none, 2 writes, 5 OUTs
  [1]
  $ cat short.io
  01 48
  01 65
  01 6c
  01 6c
  01 6f
