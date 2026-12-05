What the workflows do with an output directory: stage-uploads.sh fills upload/ with the CPU artifacts, and
summary-check.sh passes the summaries apart from it.

  $ scripts=$PWD/../../scripts rom=$PWD/../../../thirdparty/emu80v4/dist/rk86
  $ export SUMMARY_CHECKER=$PWD/../../../observatory/rk86/summary/rk86_summary_check.exe
  $ staged() { test -d out/upload && (cd out/upload && find . ! -type d | sort); }
  $ mkdir -p out/rtl out/pre out/rk86/private out/rk86/summary
  $ echo run > out/rtl/a.run.txt; echo vm > out/pre/vm.log; echo other > out/rtl/a.bin
  $ echo screen > out/rk86/private/screen.txt
  $ echo '{"case":"boot","ranges":[],"match":true,"counts":{}}' > out/rk86/summary/boot.json

Only listed files, nothing of rk86/:

  $ $scripts/stage-uploads.sh out
  stage-uploads: 2 files staged
  $ staged
  ./pre/vm.log
  ./rtl/a.run.txt

A listed file with monitor bytes: the scan fails, upload/ is emptied, the summary still goes out:

  $ od -An -v -tx1 -N 64 $rom/rk86.rom > out/dump.txt
  $ $scripts/stage-uploads.sh out
  rom-scan: ./dump.txt: monitor or font bytes
  stage-uploads: the scan failed, nothing staged
  [1]
  $ staged
  $ $scripts/summary-check.sh out
  summary-check: 1 summaries
  $ ls out/rk86/summary
  boot.json

The workflows upload summaries only if their check succeeded. It fails when the checker cannot run, when it
writes nothing, and when one file of several is no summary:

  $ SUMMARY_CHECKER=./missing $scripts/summary-check.sh out > log 2>&1
  [1]
  $ tail -n 1 log
  summary-check: the check failed
  $ SUMMARY_CHECKER=true $scripts/summary-check.sh out
  summary-check: no verdict on 1 files
  [1]
  $ od -An -v -tx1 -N 64 $rom/rk86.rom > out/rk86/summary/dump.json
  $ $scripts/summary-check.sh out
  summary-check: dump.json: not a summary
  summary-check: the check failed
  [1]
  $ rm out/rk86/summary/dump.json

With the scan skipped nothing is staged either, planted file or not:

  $ ROM_SCAN=true $scripts/stage-uploads.sh out
  stage-uploads: no verdict on 3 files, nothing staged
  [1]
  $ staged
  $ rm out/dump.txt
  $ ROM_SCAN=true $scripts/stage-uploads.sh out
  stage-uploads: no verdict on 2 files, nothing staged
  [1]
  $ staged

A listed name that leads elsewhere, as a link itself or through a linked directory:

  $ ln -s rk86/private/screen.txt out/link.txt
  $ $scripts/stage-uploads.sh out
  stage-uploads: link.txt: not a plain file
  [1]
  $ staged
  $ rm out/link.txt && ln -s rk86/private out/synth && echo x > out/rk86/private/x.log
  $ $scripts/stage-uploads.sh out
  stage-uploads: synth/x.log: not a plain file
  [1]
  $ staged

Staging that never ran leaves no upload/, and the summary check does not need it:

  $ mkdir -p fresh/rk86/summary && cp out/rk86/summary/boot.json fresh/rk86/summary/
  $ $scripts/summary-check.sh fresh
  summary-check: 1 summaries
  $ test ! -e fresh/upload
