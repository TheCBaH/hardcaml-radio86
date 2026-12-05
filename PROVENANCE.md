# Provenance of the Radio-86RK sources

Two third-party repositories are submodules, fetched with `git submodule update --init`. Nothing of them
is copied into this repository.

| Submodule | Upstream and commit | Licence | Read by the build |
| --- | --- | --- | --- |
| `thirdparty/emu80v4` | [vpyk/emu80v4](https://github.com/vpyk/emu80v4) `6b19c0d7c68e93f1225e9546f983af00d7a94051` | GPL-3.0 for the emulator (`COPYING.txt`, `README.md`) | `dist/rk86/rk86.rom`, `dist/rk86/sgr.bin` |
| `thirdparty/rk86-monitor` | [begoon/rk86-monitor](https://github.com/begoon/rk86-monitor) `7d8e9f0cbe3096ba3412e2e6178cb35500cad482` | none stated | `monitor.sym` |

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

None of this is committed, CI publishes none of the ROM-bearing outputs (README, "What CI publishes"), and
whether a release carries any is decided for each release.
