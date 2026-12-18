# hardcaml-radio86

[![build](https://github.com/TheCBaH/hardcaml-radio86/actions/workflows/build.yml/badge.svg?branch=devel)](https://github.com/TheCBaH/hardcaml-radio86/actions/workflows/build.yml)

An Intel 8080 (KR580VM80A) for the Radio-86RK, in Hardcaml. This repository starts with the
**observation** side: reading waveforms of an existing 8080 core and turning them into bus transfers,
instructions and register state, checked against an independent behavioural model. The Hardcaml CPU
(goal P) is added beside it and observed with the same library.

The Radio-86RK console runs in the browser: **<https://thecbah.github.io/hardcaml-radio86/>**, built from `main` by
the `web` workflow (see [Radio-86RK](#radio-86rk) and the one exception to the ROM rule below).

## Layout

| Directory | Holds | Depends on |
| --- | --- | --- |
| [`observatory/`](observatory/) | The common i8080 observation: `i8080_trace`, `i8080_observe`, the manifest format and the shared test support. | no RTL |
| [`thirdparty/vm80a/`](thirdparty/vm80a/) | What is specific to the third-party core: its manifest, the release fetch (pinned by SHA-256), the golden events, the lockstep known list and the simulator-driven tests. | the observatory |
| [`local/`](local/) | What is specific to the locally generated core: the Hardcaml RTL (`i8080_rtl`), its harness and `i8080_rtl_run`, its manifest and tests. | the observatory |

Tests follow the same split: `make test-observatory`, `make test-vm80a` and `make test-local` are the unit
tests of each part; `observe-test`, `lockstep-test` (third-party) and `rtl-test` (local) drive the
simulators. The common tests use their own synthetic bench (`observatory/test/reference.json`), not either
core's manifest.

## Radio-86RK

The machine around the core is `Rk86.Top` in `local/rk86`: RAM, the monitor, the 8255 with the keyboard and
the tape, the 8257 and the 8275 with its dots from the font, and the speaker; it boots the monitor to its
prompt, shows it and takes typing. Its analysis is in `observatory/rk86`: the monitor's symbols, the
[trace profile](observatory/README.md#the-rk-trace-profile-rk861) with its bus commit stream, the
[analyzer](observatory/README.md#the-rk-analyzer) and the lockstep. The build reads the monitor, the font and the symbols from two submodules,
`git submodule update --init`; [PROVENANCE.md](PROVENANCE.md) records where the bytes come from and which
outputs hold them.

## The observatory

`i8080_trace` (library) and `i8080_observe` (command):

| Layer | What it does |
| --- | --- |
| `Manifest` | Versioned JSON (`i8080-observation-manifest/1`): clock, sample rule and enable, and the path, width and kind (`pin` or `register`) of every pin and internal register. A path the trace lacks, or a width that differs, is a hard error that names every such probe. |
| `Observe` | Binds the manifest to a VCD or FST with [hwfrp](https://github.com/TheCBaH/coralview/tree/main/hwfrp) and samples one `Frame` per T-state. One `Bind.collect` pass names every probe that does not resolve; the run reports `Diag.summarize` (signals never driven, constant, unknown at the end). |
| `Discover` | Finds the manifest's probes in the trace's declarations, listed by ovcd (`Ovcd_signals`, the lines of `vcd_dump --list-signals --format jsonl`): hints for a path that moved or is misspelt, and a re-pathed manifest when each probe has one candidate. |
| `Trail` | The executed instructions with the state each updated: changed registers, memory bytes written (with the byte they replaced when the capture showed it) and port transfers. |
| `Bus` | Machine cycles from the pins: accepted transfers (not strobes), waits, reset epochs, halt acknowledge. Cycles that do not finish are reported as such. |
| `Instr`, `Regs` | Instruction spans decoded with Rivet's i8080 decoder, and register snapshots from the core's flops. |
| `Lockstep` | The observed instructions replayed one by one in Rivet's behavioural model: PC, bytes, ordered data accesses, registers and T-states. |
| `Events`, `Perfetto`, `Export` | JSON lines, text and Perfetto lanes, and an export directory that `replay` reproduces byte for byte. |

Unknown data (X or Z in the waveform, a masked cell in a hand-written trace) is carried as unknown and
reported; it is never turned into zero.

```sh
i8080_observe check    --manifest thirdparty/vm80a/manifest.json --trace run.fst
i8080_observe observe  --manifest thirdparty/vm80a/manifest.json --trace run.fst --print --export out/run
i8080_observe replay   out/run
i8080_observe lockstep --manifest thirdparty/vm80a/manifest.json --trace pre.fst --program 8080PRE.COM --shim <dir>
i8080_observe k4       --manifest thirdparty/vm80a/manifest.json --hand mvi-sta-hlt.trace --against run.fst
i8080_observe trail    --manifest thirdparty/vm80a/manifest.json --trace run.fst
i8080_observe signals  --trace run.fst --like pin_
i8080_observe discover --manifest thirdparty/vm80a/manifest.json --trace other.fst --write moved.json
```

The manifest format is in [observatory/docs/manifest.md](observatory/docs/manifest.md); what was found reading vm80a is in
[thirdparty/vm80a/README.md](thirdparty/vm80a/README.md).

## The Hardcaml core (`local/`)

`i8080_rtl` (library, `local/rtl`) and `i8080_rtl_run` (command): the 8080 in Hardcaml v0.17.1 with **all 256
opcodes**, I/O, `HOLD`/`HLDA` and `INT`/`INTA`, on one sequencing ROM built from `Plan`, the bus-visible
machine cycles of each opcode. One enabled cycle is one T-state (`tick`), the pins are a function of
the state only, and the observation ports (`sample`, `acc`, `bc`.. `pc`, `wz`, the flags, `tstate`, `cycle`,
`accept`, `opcode`) carry the register and control state.

| Module | What it does |
| --- | --- |
| `Plan` | Per opcode: the machine cycles the pins show (status word, T-states, address source). DAD's idle cycles and the fifth state of PUSH, CALL, RST, Rcc and XTHL's last write are extra T-states of the cycle before, as on vm80a. Pure data, tested against Rivet's table. |
| `Alu` | The arithmetic as functions over any `Comb.S`: the ALU, INR/DCR, the rotates, DAA and the flag byte. The core instantiates them on signals; the tests evaluate them on `Bits` for every input against Rivet's model. |
| `Core` | The datapath and sequencer (`local/rtl/core.ml`): register file, ALU, flags, DAA, stack, calls, hold and interrupt acknowledge. A cycle's effects happen in its last T-state. |
| `Stimulus` | The K4 stimulus schedule: `ready`, `hold`, `int`, `reset` from a sample or a machine cycle (`m5+1`), `io` bytes per port, `inta` bytes and, for a machine with a keyboard (the core's harness refuses them), `key <name> down\|up`. |
| `Harness` | Cyclesim around the core with 64 KiB of RAM and I/O ports: runs a program (optionally the K5 shim behind the release's boot preamble), stops at the halt cycle or after an OUT to a stop port, counts T-states (K2), records writes and OUTs and the K4 pin trace, and writes the `Vcd.wrap` waveform. |

The waveform is read by the same `i8080_observe` as the vm80a traces, with `local/manifest.json`:
the clock is `inputs.clock`, the sample strobe `outputs.sample`, **sampled after the rising edge** (see
`observatory/docs/manifest.md`), and `do` is qualified by `dout_en`. The fixture takes 27 T-states (29 with two waits)
with one write of `2a` to `2000`.

```sh
i8080_rtl_run run --hex --image mvi-sta-hlt.run.img --stim mvi-sta-hlt.stim --vcd run.vcd --pin-trace run.trace
i8080_rtl_run com 8080PRE.COM --vcd pre.vcd          # a CP/M .COM under the K5 shim
i8080_observe observe --manifest local/manifest.json --trace run.vcd --print
make rtl-test      # the fixtures, 8080PRE and io-console against vm80a_sim, replay, a faster clock
make rtl-lockstep-test   # Rivet's seeded programs on the core, in lockstep with the model
```

## Pins, nothing built

- hwfrp (coralview `344cc43`) and Rivet (`0880ba4`) are opam pins, in `.devcontainer/devcontainer.json`
  and `hardcaml-radio86.opam.template`. `make pin-check` keeps the Rivet and `err_trace` commits of the
  pins in agreement with `scripts/rivet.pin`, from which `scripts/rivet-tool.sh` builds Rivet's seeded
  program generator.
- `vm80a_sim` and the exerciser images come from the
  [devcontainer.retrocpu-tools](https://github.com/TheCBaH/devcontainer.retrocpu-tools) release named in
  `scripts/retrocpu.pin`, by tag and SHA-256 (`scripts/retrocpu-fetch.sh` refuses anything else). No
  simulator or assembler is built here; Icarus Verilog and Verilator are the image's Debian packages.
- yosys, nextpnr and fpga-as in the image are the prebuilt static musl tools of a
  [devcontainer.openxc7](https://github.com/TheCBaH/devcontainer.openxc7) release, pinned by tag and
  SHA-256 in `.devcontainer/Dockerfile`.

## Tests

`make ci`: format check, build, `signals-check` (every
[signal registry](observatory/README.md#the-signal-registry-check-make-signals-check) against a waveform of its producer), unit tests (ppx_expect, no simulator needed; they include every input of
the core's ALU against Rivet's model and all 256 opcodes of the core, from three starting states, replayed in Rivet's model), `observe-test` (the
MVI/STA/HLT fixtures against the K4 hand traces and the committed events, a manifest that names a missing
path, `8080PRE` in lockstep with planted model bugs, byte-exact replay) and `lockstep-test` (24 seeded
programs of 150 units under `vm80a_sim`, against the model; a planted bug must be caught), `rtl-test` (the Hardcaml
core's fixtures, then `io-console`, the interrupt fixtures, a HOLD schedule and `8080PRE` run on both cores: the
same OUTs, T-states, bus transfers and instructions, and for HOLD and INT the same control pins in every T-state), `rk86-test` (the RK86
chips and the machine) and `rk86-verilog-test` (the machine's emitted Verilog under Verilator: the boot to two
settled frames of the monitor prompt, a preloaded RAM across a RESET and a stalled status read, observed as in
Cyclesim and compared), `rk86-long-test` (the `boot` and `go_break` cases for 150 fields in Verilator, from their RAM images and typed keys, the last field the screen of Cyclesim's run), `verilog-test` (the emitted Verilog under Icarus Verilog: the generated testbench replays the
inputs of Cyclesim's runs and compares every output in every clock cycle) and `rtl-lockstep-test` (the same seeded programs on the Hardcaml core).

`make exerciser-test` is not part of `make ci` (about half an hour of one core; the `exerciser` workflow runs
it when the RTL changes): `8080EX1` on the emitted Verilog under Verilator, with the bench that
`i8080_rtl_run verilog --bench` writes (RAM, the K5 shim, the console). 25 of 25 groups `OK` in 23,803,352,043
T-states, the count of Rivet's model and of `vm80a_sim`.

`observatory/lockstep-known.txt` lists the differences between the core and the model that were investigated;
anything else stops the run.

## What CI publishes

The workflows upload `out/upload/` and `out/rk86/summary/*.json`, nothing else. `make stage-uploads`
(`local/scripts/stage-uploads.sh`) fills `out/upload/` from an allowlist of the CPU artifacts, never from
`out/rk86/`, and leaves it empty unless `rom-scan.sh` passes every file: a backstop that knows eight-byte
pieces of the RK86 monitor and font, raw or as hex, and the monitor's strings. A summary has one shape,
`Rk86_summary` (`observatory/rk86/summary`): a case name, address ranges, a match flag and counts.
`summary-check.sh` rewrites each through that type's codec, refusing unknown or repeated members, and runs
`rom-scan.sh` on the result; the workflows upload summaries only if it succeeds.

The one exception is the web console's site, which may be published with GitHub Pages: the
`deploy` job of `web.yml` uploads it and publishes it from `main`, only while the repository variable
`PAGES_PREVIEW` is `true` and once `local/scripts/pages-gate.sh` finds the branch still at the commit and
`build.yml` and `rk86.yml` green for it. It holds ROM bytes: `rk86.wasm` has the monitor and the font as the
circuit's ROMs, `roms/sgr.bin` is the font, and `tapes/TETRIS1.RK` and `tapes/XONIX.RK` are the games. `make
web-site` assembles it and `make web-site-check` refuses it unless it is exactly the files of
[`local/web/site.manifest`](local/web/site.manifest), the hosted ones are those of
[PROVENANCE.md](PROVENANCE.md), its `about.html` attributes them and no other file holds ROM bytes. No ROM of a user's is hosted.

## Licence

MIT. vm80a is CC BY 3.0 (1801BM1), used unmodified through the released `vm80a_sim`.
