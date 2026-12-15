A live session exported as the browser does, its frames checked against a native replay of the
archive.

  $ export RK86_OUT=$PWD/out
  $ unset CI TMPDIR
  $ check=$PWD/../../bin/rk86_cells_check.exe
  $ ./record.exe
  2 frames
  keys at 160000
  reset at 400000
  $ tar -tf session.tar
  session.log
  images/e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855.bin
  $ $check --bundle session.tar --frames frames.txt
  2 frames equal

Without recorded frames the last one is printed:

  $ $check --bundle session.tar > last.txt
  $ tail -n 1 frames.txt | cmp - last.txt

A frame that differs, a clock at which no frame ends, no frame at all and a damaged archive:

  $ sed '1s/.$/f/' frames.txt > other.txt
  $ $check --bundle session.tar --frames other.txt
  rk86_cells_check: the frame at 321123 differs
  [1]
  $ sed '1s/^[0-9]*/1/' frames.txt > clock.txt
  $ $check --bundle session.tar --frames clock.txt
  rk86_cells_check: no frame of the replay ends at 1
  [1]
  $ : > none.txt
  $ $check --bundle session.tar --frames none.txt
  rk86_cells_check: no frame is recorded
  [2]
  $ head -c 700 session.tar > short.tar
  $ $check --bundle short.tar --frames frames.txt
  rk86_cells_check: truncated archive
  [2]
