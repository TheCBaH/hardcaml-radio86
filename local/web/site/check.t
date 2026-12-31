The site's check accepts the listed files and refuses what may not be published. The built files are
stand-ins here.

  $ root=../../.. rom=../../../thirdparty/emu80v4/dist/rk86
  $ check=$root/local/scripts/web-site-check.sh
  $ site() {
  >   rm -rf site && mkdir -p site/roms site/tapes
  >   for f in $(awk '!/^#/ && NF { print $1 }' ../site.manifest); do echo stub > site/$f; done
  >   cat ../app/index.html > site/index.html
  >   cat ../app/about.html.in > site/about.html
  >   cat $rom/sgr.bin > site/roms/sgr.bin
  >   cat $rom/sdcard/GAMES/TETRIS1.RK > site/tapes/TETRIS1.RK
  >   cat $rom/sdcard/GAMES/XONIX.RK > site/tapes/XONIX.RK
  > }
  $ edit() { sed "$1" site/$2 > edited && cat edited > site/$2; }

  $ site && $check site
  web-site-check: 17 files

A file that is not listed, and one that is not there:

  $ site && echo > site/roms/rk86.rom && $check site
  web-site-check: not in the manifest: roms/rk86.rom
  [1]
  $ site && rm site/main.mjs && $check site
  web-site-check: missing: main.mjs
  [1]
  $ site && ln -sf ../../site/styles.css site/main.mjs && $check site
  web-site-check: main.mjs: not a plain file
  [1]

A hosted file that is not the recorded one:

  $ site && echo >> site/roms/sgr.bin && $check site
  web-site-check: roms/sgr.bin: not the file of PROVENANCE.md
  [1]
  $ site && cat site/tapes/XONIX.RK > site/tapes/TETRIS1.RK && $check site
  web-site-check: tapes/TETRIS1.RK: not the file of PROVENANCE.md
  [1]

The build's name not written into the worker:

  $ site && cat ../app/worker.mjs > site/worker.mjs && $check site
  web-site-check: worker.mjs: the commit is not written in
  [1]

No attribution, a digest of it or the restored byte:

  $ site && rm site/about.html && $check site
  web-site-check: missing: about.html
  [1]
  $ site && edit '/<dt><code>tapes\/XONIX.RK/d' about.html && $check site
  web-site-check: about.html: no entry for tapes/XONIX.RK
  [1]
  $ site && edit 's/8f3d4722/00000000/' about.html && $check site
  web-site-check: about.html: no 8f3d472203e550e9854dd79e1f44628635581ed0 for rk86.wasm
  [1]
  $ site && edit 's/F890/F000/' about.html && $check site
  web-site-check: about.html: the F890 byte is not said
  [1]

ROM bytes in a file that may not hold them:

  $ site && dd if=$rom/rk86.rom bs=1 skip=256 count=64 2> /dev/null >> site/main.mjs && $check site
  rom-scan: site/main.mjs: monitor or font bytes
  web-site-check: ROM bytes in a file that may not hold them
  [1]
