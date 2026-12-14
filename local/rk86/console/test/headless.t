The command line of headless mode, and a session recorded, replayed and run again.

  $ export RK86_OUT=$PWD/out
  $ unset CI TMPDIR
  $ console=$PWD/../../../bin/rk86_console.exe
  $ : > empty.bin

  $ CI=1 $console --headless --clocks 100 --print-text
  rk86_console: --print-text is refused when CI is set
  [2]
  $ $console --session empty.bin
  rk86_console: --session, --bundle, --frames-dir and --print-text need --headless
  [2]
  $ $console --headless --clocks 100 --frames-dir /tmp/elsewhere
  rk86_console: --frames-dir must be under the private output tree
  [2]
  $ $console < /dev/null
  rk86_console: stdin is not a terminal (--headless runs without one)
  [2]
  $ $console --headless --clocks 100 --type 'é'
  rk86_console: --type has a character the RK86 cannot type
  [2]

A session of a reset, recorded, and run as logged on the same and on another path:

  $ $console --headless --clocks 400000 --record base | sed 's/screen .*/screen HASH/'
  headless: 400000 clocks, 1 frames, 0 written, 0 key lines, screen HASH
  $ log=out/rk86/private/sessions/base/session.log
  $ sed 's/^400000 stop$/100000 reset\n400000 stop/' $log > reset.log
  $ grep -c reset reset.log
  1
  $ $console --headless --session reset.log --image empty.bin --record reset | sed 's/screen .*/screen HASH/'
  headless: 400000 clocks, 0 frames, 0 written, 0 key lines, screen HASH
  $ grep -c '^100000 reset' out/rk86/private/sessions/reset/session.log
  1
  $ a=$($console replay --bundle out/rk86/private/sessions/reset)
  $ b=$($console replay --session reset.log --image empty.bin)
  $ echo "$a" | sed 's/[0-9]* events, sha256 .*/N events, sha256 HASH/'
  replay: ended at 400000, N events, sha256 HASH
  $ test "$a" = "$b" && echo same
  same

A tar archive of the bundle replays as its directory does, and a cut one is refused:

  $ tar --format=ustar -cf reset.tar -C out/rk86/private/sessions/reset session.log images
  $ test "$a" = "$($console replay --bundle reset.tar)" && echo same
  same
  $ head -c 700 reset.tar > short.tar
  $ $console replay --bundle short.tar
  rk86_console: truncated archive
  [2]

A missing image is an error that names the digest, before anything runs:

  $ $console replay --session reset.log
  rk86_console: image e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855 is missing
  [2]

The frames of a run go under the private tree, a text file for each change of the screen:

  $ $console --headless --clocks 400000 --frames-dir $PWD/out/rk86/private/frames | sed 's/screen .*/screen HASH/'
  headless: 400000 clocks, 1 frames, 1 written, 0 key lines, screen HASH
  $ ls out/rk86/private/frames | head -1
  frame-00000.txt

The key policy and the keys played: refused forms, and a game key pressed and released over a run:

  $ $console --headless --clocks 100 --policy game --type A
  rk86_console: --policy game is for a guest that is not typed to
  [2]
  $ $console --headless --clocks 100 --play nokey@10
  rk86_console: --play nokey@10: KEY@MS[+HOLD] with a key of the RK86
  [2]
  $ $console --headless --clocks 2100000 --policy game --play space@1+5 | sed 's/screen .*/screen HASH/'
  headless: 2100000 clocks, 6 frames, 0 written, 2 key lines, screen HASH
