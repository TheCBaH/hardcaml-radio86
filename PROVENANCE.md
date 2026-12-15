# Provenance of the Radio-86RK sources

Three third-party repositories are submodules, fetched with `git submodule update --init`. Nothing of them
is copied into this repository.

| Submodule | Upstream and commit | Licence | Read by the build |
| --- | --- | --- | --- |
| `thirdparty/emu80v4` | [vpyk/emu80v4](https://github.com/vpyk/emu80v4) `6b19c0d7c68e93f1225e9546f983af00d7a94051` | GPL-3.0 for the emulator (`COPYING.txt`, `README.md`) | `dist/rk86/rk86.rom`, `dist/rk86/sgr.bin` |
| `thirdparty/rk86-monitor` | [begoon/rk86-monitor](https://github.com/begoon/rk86-monitor) `7d8e9f0cbe3096ba3412e2e6178cb35500cad482` | none stated | `monitor.sym` |
| `thirdparty/rk86-js` | [begoon/rk86-js](https://github.com/begoon/rk86-js) `63c1a99e416b507e0a25add4ab378b31839bcae9` | none detected by GitHub | `tests/screens/TETRIS1.RKR/{6,12}s.txt` and `XONIX2.RKR/{6,12}s.txt`, `static/files/{TETRIS1,XONIX2}.RKR`, by the oracle at run time (`engine_slow --oracle`) |

## Emu80's code

Emu80 is under the GPL-3.0. None of its code is compiled, linked or copied here. That licence is stated for
the emulator; it is not evidence of rights to the ROM images under `dist/`, which are recorded one by one
below, with no licence of their own.

## The ROMs

`local/rk86/gen/gen_roms.ml` reads the two files at build time and fails the build on any other bytes.

| Asset | Size | SHA-1 of the file | Evidence |
| --- | --- | --- | --- |
| Monitor, `dist/rk86/rk86.rom` at the commit above | 2048 | `50c70fe53a10df7fe176056d8d874dbbafb9e9ed` | With the one byte below restored, SHA-1 `8f3d472203e550e9854dd79e1f44628635581ed0`: MAME's `radio86` `bios.rom` (`src/mame/ussr/radio86.cpp` at `ccc8b7d`) and `original/mon32.bin` of rk86-monitor |
| Font, `dist/rk86/sgr.bin` at the commit above | 1024 | `8652787603bee9b4da204745e3b2aa07a4783dfc` | Used as it is: MAME's `radio86.fnt` (same file and commit) |

The restored byte is at offset `0090`, address `F890`: Emu80 holds `E0` where the original monitor holds
`F0`. Emu80 4.0.277 (commit `4817fb3`, 2017-12-30) changed it so that the monitor's reserved `U` command
starts RK-DOS, which its configuration maps at `E000` instead of `F000` (`whatsnew.txt`).

## The monitor's symbols

rk86-monitor has no licence file and states none. Only the names and values in `monitor.sym` are read, into
`observatory/rk86` (`Labels`). Its `monitor.asm` is reading material.

## What embeds these bytes

- The generated `rk86_rom_data.ml` under `_build/`, and every library and executable that links
  `hardcaml-radio86.rk86`, hold the monitor and the font.
- `hardcaml-radio86.rk86_observe` holds the symbol names and values.
- The Verilog, netlists, waveforms, memory dumps, traces and screens of a machine that runs the monitor or
  shows the font hold ROM bytes too.

None of this is committed. CI publishes none of the ROM-bearing outputs but the files of the site below
(README, "What CI publishes"), and whether a release carries any is decided for each release.

## What the site publishes

The files of the web console's site that hold these bytes. `about.html` there attributes each of them, and
`web-site-check.sh` compares the hosted ones with the tables of this file.

| File of the site | What it holds |
| --- | --- |
| `rk86.wasm` | The monitor, with the restored byte, and the font, compiled into the circuit |
| `roms/sgr.bin` | The font |
| `tapes/TETRIS1.RK` | The game tape of that name (below) |
| `tapes/XONIX.RK` | The game tape of that name (below) |

## The game tapes

`thirdparty/emu80v4/dist/rk86/sdcard/GAMES/` holds RK86 tape images. They are read at run time by the tests
and the console (`Tape`, `rk86_console --load`) and are never copied or committed here: only the hashes,
ranges and trailers below are. A tape is an optional `E6`, the start and end addresses (big-endian), the
payload, and a trailer, one or more `00` then `E6 hi lo`, holding the checksum of the payload (`Tape.checksum`, from rk86-js
`rk86_check_sum.ts` at `63c1a99`). Programs are treated like the ROMs: their bytes and screens stay out of
committed files.

The tests check every row against the files at run time: the SHA-256 against this table, the range, and
the trailer with `Tape.parse`. `TETRIS1.RK`, `XONIX.RK`, `XONIX-S.RK`, `KLAD.RK` and `PITON.RK` parse as they are; the others carry a
5-byte `00 00 E6 hi lo` or other bytes after the payload, which `Tape.parse` rejects unless it is lenient.

| File | Bytes | SHA-256 | Range | After the payload |
| --- | --- | --- | --- | --- |
| `GAMES/TETRIS1.RK` | 1288 | `ee3273b7e83d57245942fb29f566c383f8893b61115115e4dcd0099a40c5f8f6` | `0000-04FF` | `00 E6 5CC1`, verified |
| `GAMES/XONIX.RK` | 1995 | `b0686edfbd3b2c50245da0e371d80551331c7ee0acbfe72acaa1481713a5cb27` | `0000-07C2` | `00 E6 6D16`, verified |
| `GAMES/XONIX-S.RK` | 2057 | `7b340235b3b39c19c2867c080584315a1baeccfa22ca5b0d84ee4db08e2e6eb5` | `0000-07FF` | `00 00 E6 6493`: 5 bytes, verified |
| `GAMES/TETR2.RK` | 3212 | `b893bed425d0e8bde891ddfe6faf7e91b648dfd3c1e4c3d0b4615626fc956ed4` | `0000-0C61` | `00 00 E6 D482` and 33 more bytes: 38 bytes, the checksum is the payload's |
| `GAMES/TETRIS4.RK` | 1644 | `20e8ba94e90e691e80c93d1542c70974c4cbbe02a0dec1c7349c3fa0a72e737a` | `3000-365F` | `00 00 E6 DB92` and 3 more bytes: 8 bytes, the checksum is the payload's |
| `GAMES/XONIX1.RK` | 2828 | `f065e486d019b37c479c17c8fa01984b070114ab6b62c53c0204e02efb9015f6` | `0000-0AFF` | `00 00 E6 DC0A` and 3 more bytes: 8 bytes, the checksum is the payload's |
| `GAMES/KLAD.RK` | 13145 | `ff7ffc96e5adfe129133a51262d31e7ef37c3ac140a5daa4831fc1a2f58f5f1f` | `0000-334F` | `00 00 E6 8AA2`: 5 bytes, verified |
| `GAMES/PITON.RK` | 402 | `1db4f8ea1ea004a8f433a3085b2d87c885802cf6297531ccbba658b0b1cf13e9` | `1100-1288` | `00 00 E6 42C5`: 5 bytes, verified |

The ranges are the header's. The same blobs appear in rk86-js (`TETRIS1.RKR` is `GAMES/TETRIS1.RK` and `XONIX2.RKR` is `GAMES/XONIX.RK`, checked by digest at run time), rk86-py and rk86-maximite (design,
section 8); the SHA-256 values are of the files at the commit above.
