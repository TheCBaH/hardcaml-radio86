The tape of --load: refused forms, and a tape as the initial image of a recorded run.

  $ export RK86_OUT=$PWD/out
  $ unset CI TMPDIR
  $ console=$PWD/../../../bin/rk86_console.exe
  $ : > empty.bin

A tape of jmp 0000 at 0000, with its trailer:

  $ printf '\000\000\000\002\303\000\000\000\346\303\303' > loop.rk
  $ printf 'xx' > bad.rk
  $ $console --headless --clocks 100 --load bad.rk
  rk86_console: bad.rk: truncated header
  [2]
  $ $console --headless --clocks 100 --load loop.rk --image empty.bin
  rk86_console: --load is an alternative to --image, --session and --bundle
  [2]
  $ printf '\000\000\000\002\303\000\000\000\346\303\303x' > extra.rk
  $ $console --headless --clocks 100 --load extra.rk
  rk86_console: extra.rk: 1 trailing bytes
  [2]
  $ $console --headless --clocks 100 --load extra.rk --lenient
  rk86_console: extra.rk: warning: 1 trailing bytes ignored
  headless: 100 clocks, 0 frames, 0 written, 0 key lines, screen none

The image of the run is the tape's, zeros after its payload, and G is typed when the monitor waits
for a key:

  $ $console --headless --clocks 2100000 --load loop.rk --record tape | sed 's/screen .*/screen HASH/'
  headless: 2100000 clocks, 6 frames, 0 written, 1 key lines, screen HASH
  $ log=out/rk86/private/sessions/tape/session.log
  $ { printf '\303\000\000'; head -c 32765 /dev/zero; } | sha256sum | cut -d' ' -f1 > want
  $ grep -c "$(cat want)" $log
  1
  $ grep -c ' load ' $log
  0
  [1]
  $ test "$(grep -c ' keys ' $log)" -ge 1 && echo launched
  launched
  $ ls out/rk86/private/sessions/tape/images | wc -l
  1
