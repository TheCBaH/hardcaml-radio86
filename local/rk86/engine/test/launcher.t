The launcher puts TMPDIR inside the private output tree of the root the binary resolves.

  $ launcher=$PWD/../../../scripts/rk86-console.sh
  $ export RK86_CONSOLE=$PWD/../../../bin/rk86_console.exe
  $ unset RK86_OUT TMPDIR
  $ mkdir -p repo/sub && touch repo/dune-project
  $ cd repo/sub

The default root is the repository's out:

  $ $launcher --engine c --check-env
  rk86_console: environment ok
  $ test -d ../out/rk86/private/tmp && echo made
  made
  $ $RK86_CONSOLE --print-out-root | sed "s|^$(dirname $PWD)/||"
  out

RK86_OUT and --out, which wins:

  $ RK86_OUT=$PWD/env $launcher --engine verilator --check-env
  rk86_console: environment ok
  $ test -d env/rk86/private/tmp && echo made
  made
  $ $launcher --engine c --check-env --out $PWD/flag
  rk86_console: environment ok
  $ test -d flag/rk86/private/tmp && echo made
  made
  $ RK86_OUT=$PWD/env $launcher --engine c --check-env --out $PWD/flag2
  rk86_console: environment ok
  $ test -d flag2/rk86/private/tmp && echo made
  made

The binary alone, with TMPDIR set by hand outside the root, or not set, refuses a native backend and not
Cyclesim, the batched engine included:

  $ TMPDIR=/tmp $RK86_CONSOLE --engine c --check-env
  native engines need TMPDIR under <out>/rk86/private/tmp: start rk86_console through local/scripts/rk86-console.sh
  [2]
  $ TMPDIR=$PWD/../out/rk86/private/tmp/../.. $RK86_CONSOLE --engine verilator --check-env
  native engines need TMPDIR under <out>/rk86/private/tmp: start rk86_console through local/scripts/rk86-console.sh
  [2]
  $ $RK86_CONSOLE --engine batched --check-env
  native engines need TMPDIR under <out>/rk86/private/tmp: start rk86_console through local/scripts/rk86-console.sh
  [2]
  $ $RK86_CONSOLE --engine cyclesim --check-env
  rk86_console: environment ok

bench takes the same options:

  $ $RK86_CONSOLE bench --engine c --check-env
  native engines need TMPDIR under <out>/rk86/private/tmp: start rk86_console through local/scripts/rk86-console.sh
  [2]
  $ $launcher bench --engine verilator --check-env
  rk86_console: environment ok

A directory that does not exist is refused too, and the right one passes:

  $ tmp=$(dirname $PWD)/out/rk86/private/tmp
  $ TMPDIR=$tmp/none $RK86_CONSOLE --engine c --check-env
  native engines need TMPDIR under <out>/rk86/private/tmp: start rk86_console through local/scripts/rk86-console.sh
  [2]
  $ TMPDIR=$tmp $RK86_CONSOLE --engine c --check-env
  rk86_console: environment ok
