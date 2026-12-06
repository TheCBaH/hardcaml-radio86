rom-scan finds the RK86 monitor and font in the forms it knows and names the file, never the bytes.
The planted files are cut from the submodule here.

  $ scripts=../../scripts rom=../../../thirdparty/emu80v4/dist/rk86
  $ cut_bytes() { dd if=$1 bs=1 skip=$(($2)) count=$3 2> /dev/null; }
  $ hex() { od -An -v -tx1; }
  $ planted() { rm -rf d && mkdir d && { echo before; cat; echo; echo after; } > d/$1 && $scripts/rom-scan.sh d; }

Data of its own passes:

  $ echo 'write 2a@2000 00 00 00 00 00 00 00 00 0123456789abcdef' | planted clean.txt
  rom-scan: clean 1 files

The monitor and the font, as raw bytes:

  $ cut_bytes $rom/rk86.rom 0x100 64 | planted monitor.bin
  rom-scan: d/monitor.bin: monitor or font bytes
  [1]
  $ planted font.bin < $rom/sgr.bin
  rom-scan: d/font.bin: monitor or font bytes
  [1]

As spaced hex in either case, wrapped over lines or comma separated, and unspaced:

  $ cut_bytes $rom/rk86.rom 0x200 16 | hex | planted spaced.txt
  rom-scan: d/spaced.txt: monitor or font bytes
  [1]
  $ cut_bytes $rom/rk86.rom 0x200 16 | hex | tr 'a-f ' 'A-F\n' | planted wrapped.txt
  rom-scan: d/wrapped.txt: monitor or font bytes
  [1]
  $ cut_bytes $rom/sgr.bin 0x208 16 | hex | sed 's/\([0-9a-f]\) /\1, /g' | planted comma.txt
  rom-scan: d/comma.txt: monitor or font bytes
  [1]
  $ cut_bytes $rom/rk86.rom 0x200 16 | hex | tr -d ' \n' | planted unspaced.txt
  rom-scan: d/unspaced.txt: monitor or font bytes
  [1]

The monitor with the byte at 0090 restored, in a window over that byte:

  $ { cut_bytes $rom/rk86.rom 0x8c 4; printf '\360'; cut_bytes $rom/rk86.rom 0x91 3; } | planted restored.bin
  rom-scan: d/restored.bin: monitor or font bytes
  [1]

Eight bytes are a window; seven pass:

  $ cut_bytes $rom/rk86.rom 0x200 8 | hex | planted eight.txt
  rom-scan: d/eight.txt: monitor or font bytes
  [1]
  $ cut_bytes $rom/rk86.rom 0x200 7 | hex | planted seven.txt
  rom-scan: clean 1 files

The banner anywhere, the prompt at the start of a line:

  $ { printf 'x '; cut_bytes $rom/rk86.rom 0x75b 10; } | planted banner.txt
  rom-scan: d/banner.txt: monitor or font bytes
  rom-scan: d/banner.txt: the monitor's banner
  [1]
  $ cut_bytes $rom/rk86.rom 0x768 3 | planted prompt.txt
  rom-scan: d/prompt.txt: the monitor's prompt
  [1]

Without the pinned ROMs there is nothing to compare with, and the scan fails:

  $ mkdir -p bare/local/scripts && cp $scripts/rom-scan.sh bare/local/scripts/
  $ bare/local/scripts/rom-scan.sh d
  rom-scan: rk86.rom: missing or not the pinned file (git submodule update --init)
  [2]
