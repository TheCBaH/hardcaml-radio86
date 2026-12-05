The standard output of observe --print on the MVI/STA/HLT fixtures, byte for byte.

  $ echo "3e 2a 32 00 20 76" > fixture.hex
  $ printf 'reset 0 @4\n' > nowait.stim
  $ printf 'reset 0 @4\nready 0 @m5+1\nready 1 @m5+3\n' > wait2.stim
  $ for f in nowait wait2; do
  >   i8080_rtl_run run --hex --image fixture.hex --stim $f.stim --vcd $f.vcd > /dev/null
  >   i8080_observe observe --manifest ../manifest.json --trace $f.vcd --print > $f.out 2> $f.err
  >   cat $f.err
  >   cat $f.out
  >   sha256sum $f.out
  > done
  34 T-states, 22 events
  reset epoch=0 at=0
  xfer fetch       a=0000 d=3e T5-7 waits=0
  xfer mem_read    a=0001 d=2a T9-11 waits=0
  xfer fetch       a=0002 d=32 T12-14 waits=0
  instr #0 0000: mvi a, 0x2a [3e 2a] T5-11 7T a:00->2a pc:0000->0002
  xfer mem_read    a=0003 d=00 T16-18 waits=0
  xfer mem_read    a=0004 d=20 T19-21 waits=0
  xfer mem_write   a=2000 d=2a T22-24 waits=0
  xfer fetch       a=0005 d=76 T25-27 waits=0
  instr #1 0002: sta 0x2000 [32 00 20] T12-24 13T pc:0002->0005
  xfer halt_ack    a=0006 d=~ T29-31 waits=0
  instr #2 0005: hlt [76] T25-31 7T pc:0005->0006
  halt-evidence first=29 n=23:a=2000,pc=0005 n=24:a=2000,pc=0005 n=25:a=0005,pc=0005 n=26:a=0005,pc=0006 n=27:a=0005,pc=0006 n=28:a=0005,pc=0006 n=29:a=0006,pc=0006 n=30:a=0006,pc=0006 n=31:a=0006,pc=0006 n=32:a=0006,pc=0006 n=33:a=0006,pc=0006
  end tstates=34 first_t1=5
  4f19993bd56a9247d85684ab3d683bad87a84aa660c4cc6db9b664e4587917a8  nowait.out
  36 T-states, 22 events
  reset epoch=0 at=0
  xfer fetch       a=0000 d=3e T5-7 waits=0
  xfer mem_read    a=0001 d=2a T9-11 waits=0
  xfer fetch       a=0002 d=32 T12-14 waits=0
  instr #0 0000: mvi a, 0x2a [3e 2a] T5-11 7T a:00->2a pc:0000->0002
  xfer mem_read    a=0003 d=00 T16-18 waits=0
  xfer mem_read    a=0004 d=20 T19-21 waits=0
  xfer mem_write   a=2000 d=2a T22-26 waits=2
  xfer fetch       a=0005 d=76 T27-29 waits=0
  instr #1 0002: sta 0x2000 [32 00 20] T12-26 15T pc:0002->0005
  xfer halt_ack    a=0006 d=~ T31-33 waits=0
  instr #2 0005: hlt [76] T27-33 7T pc:0005->0006
  halt-evidence first=31 n=25:a=2000,pc=0005 n=26:a=2000,pc=0005 n=27:a=0005,pc=0005 n=28:a=0005,pc=0006 n=29:a=0005,pc=0006 n=30:a=0005,pc=0006 n=31:a=0006,pc=0006 n=32:a=0006,pc=0006 n=33:a=0006,pc=0006 n=34:a=0006,pc=0006 n=35:a=0006,pc=0006
  end tstates=36 first_t1=5
  364cf5e4826f0669129b72968502e05b5f1d54dcd7bbd3a3680200edb829d523  wait2.out
