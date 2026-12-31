# Observatory: the RTL-independent i8080 observation

What does not depend on which 8080 is observed: it works from a manifest and a waveform, or from frames.
It names no simulator and no RTL; the third-party core ([`../thirdparty/vm80a`](../thirdparty/vm80a)) and the
locally generated one ([`../local`](../local)) each bring a manifest and use this unchanged.

| Path | What it is |
| --- | --- |
| `lib/` | `i8080_trace`: `Manifest`, `Observe`, `Discover`, `Bus`, `Instr`, `Regs`, `Trail`, `Lockstep`, `Events`, `Perfetto`, `Export` and the K4 pin-trace format (see the top-level README). |
| `bin/` | `i8080_observe`, the command over the library, and `rk86_observe`. |
| `rk86/` | `rk86_observe`: the Radio-86RK monitor's symbols, the RK trace profile, the analyzer's models and the RK lockstep (below). |
| `rk86/summary/` | `rk86_summary`: the summary an RK86 run publishes (names and numbers only), its writer, and the check `local/scripts/summary-check.sh` runs before upload. |
| `docs/manifest.md` | The manifest format. |
| `lockstep-known.txt` | Differences between Rivet's model and the hardware that were investigated (XTHL's write order); `lockstep --known` takes it, anything else stops a run. |
| `testing/` | `i8080_trace_testing`, support shared by every test directory: the hand-written K4 traces, a synthetic waveform writer (`Synth`) and programs run in Rivet's model (`Model_trace`). |
| `test/` | Unit tests that need neither RTL; they use `reference.json`, the manifest of the synthetic bench, and for the RK profile `rk86_fixture.ml`, a table of signal values played by a small circuit. |

`make test-observatory` runs them.

## The RK trace profile (`rk86/1`)

In the whole machine several 8080 pins are internal and there is a master clock faster than the CPU.
`Roles` lists the signals the profile needs: the master clock, the CPU tick enable, RESET, the CPU pins
and registers of `local/manifest.json`, the commit record (`bus_commit` and `bus_write`, `bus_addr`,
`bus_data`, `bus_owner`), PPI 1 (the strobes `ppi_read` and `ppi_write`, the pins `ppi_pa`, `ppi_pb` and
`ppi_pc`), the DMA controller (`hrq`, `dack` and `tc`; its HLDA is the CPU's) and the CRTC: its request
`drq`, the displayed positions as it scans them (`scan` and the `scan_` roles), the row buffer it fills
(`fill_buf`, `fill_field`, `fill_row`) and the strobes `frame` and `underrun`; last, `unsupported`, a
strobe each for the bus, the CRTC, PPI 1 and the DMA controller. Each waveform producer has
a binding in `Bindings`, an OCaml value naming the path of every role and the sampling edge, so a new role
does not compile until every binding names it.

Two samplers read the trace: CPU frames where the tick is high, fed to the i8080 models, and every master
clock, fed to `Commits` (a RESET between two ticks also reaches the next CPU frame). A PPI strobe gives a
`ppi` event: the register, the byte and the pins of that clock, those before a write. A master clock where
DRQ, HRQ, HLDA, DACK or TC changes gives a `dma` event with the five. Of the CRTC, `scan` gives a `scan`
event for each displayed position, a change of the fill target a `fill` event (a DMA commit goes to the
target that holds on its clock), and the strobes `frame` and `underrun` events of those names. A clock
with a bit of `unsupported` set, an access that no model here stands for, gives an `unsupported` event
naming the devices. Every event carries its master cycle.
`Commits.Mem_fold` folds the write commits over a baseline image.

```sh
rk86_observe bindings
rk86_observe observe --binding fixture --trace run.vcd --print --export out/rk86/private/run
rk86_observe replay  out/rk86/private/run
rk86_observe parity  --binding top --trace a.vcd --other-binding top-verilator --other b.vcd --settled 2
rk86_observe preload --binding top --trace a.vcd --image ram.bin
```

An export holds `manifest.json` (`rk86-manifest/1`: the profile's roles and widths, the binding as it was
run, the trace's SHA-256), the trace, `events.jsonl` and `events.txt`; `replay` reads the binding from it.
`--manifest FILE` binds a producer that is not compiled in, with a file of the same format. `parity` observes
two waveforms of one run and fails unless their events, commits, monitor reads, DMA bytes by row, displayed
fields, status reads and final registers agree; with `--settled N` the last N fields must also show one screen.
`preload` fails unless every read of RAM at 1000-7fff returns what the loaded image and the writes before it
leave, with reads before the CPU's first write and after a RESET.

## The RK analyzer

The models are folds over the profile's events; `Analysis` runs them together and `Render` writes their
records. `Raster` gives a frame for each field from the CRTC's scanout, in the character set of the font.
`Dma_feed` groups the bytes the DMA reads by the field and row they are fetched for, reads them as the 8275
does and puts them beside that field's frame: a row without its bytes must be blank, and the reason is
given. `Vram` is the video RAM at 76d0-7ff3, a baseline image and the write commits since, so a write
after a row's fetch is in it a field before it shows. `Monitor` follows the monitor by its symbols: its
phases from the cold start to a breakpoint's return, routine spans by SP, the line typed and the command
it parses to, breakpoints planted and put back, the cursor and RUS/LAT. `Keyboard_model` reads the
scan lines and rows from the PPI strobes into keys down and up, with the modifiers. `Bus_owner` counts
for each row being filled the master clocks the DMA holds the CPU, its bursts, the bytes it reads and the
CPU's transfers, and flags a commit that shares a clock with the other owner. Their tests, on `Rk86.Top`, are
in `local/rk86/analyzer`.

```sh
rk86_observe observe --binding top --trace run.vcd --ram ram.bin   # out/rk86/private/observe
rk86_observe screen  --binding top --trace run.vcd --at frame:8
rk86_observe screen  --binding top --trace run.vcd --ram ram.bin --at 2880000 --vram
```

`observe` with `--ram` or `--out` writes `models.jsonl` (`rk86-models/1`), `models.txt` and
`perfetto.json` (time in master cycles). `screen` prints one field, the one scanned at a master cycle or by
its number, or with `--vram` the video RAM then. What both write holds the monitor's screens.

## The RK lockstep

`Lockstep.Make` takes the model's memory; `Lockstep_rk86` runs it on `Rk_mem`, the RK map with its ROM, RAM
and reset shadow. Each transfer of the model is held to a commit record, so shadow, ROM and RAM reads, RAM
writes and the order of the device writes each fail under their own name; only a device read takes the
recorded byte. READY waits and HOLD time are counted apart, and each RESET starts the model again over the
same RAM. The tests, on `Rk86.Top`, are `local/rk86/test/test_rk86_lockstep.ml`.

`Lockstep_rk86.run` takes a capture; `run_trace` (`rk86_observe lockstep`) reads the waveform as it goes and
holds only the instruction being compared, the T-states and records up to the next instruction, and the
instructions a RESET may have cut short, so a run of any length takes the memory of a short one. The
tests hold the two to the same report. Measured on the waveform of 35 fields of `go_break` under Verilator
(11.2 million master clocks, 1.24 million T-states, 379 MB): 1430 MB for `run` over its capture, 35 MB for
`run_trace`; `make rk86-bounded-test` prints the peaks of the observation, export, replay, models and
lockstep of 30 fields and holds them under 100 MB.

## The signal registry check (`make signals-check`)

A signal registry is what binds a producer's signals: `local/manifest.json`, `thirdparty/vm80a/manifest.json`
and the entries of `Bindings.registry`. A change that adds, renames or removes a signal changes the
registry in the same commit. `make signals-check` (part of `make ci`) compares each with a waveform its
producer writes then, and fails on a registered path that is missing or has another width, with the
candidates it finds (for a binding, as OCaml lines to paste). For a top of this repository it also fails on
a port that is neither bound nor listed as unobserved with a reason: in `Bindings.registry` for the RK
producers, in `local/trace/cpu_registry.ml` for the core. vm80a is not ours, so only its paths are
checked. It only suggests; it rewrites nothing. A new binding needs its waveform in
`local/scripts/signals-check.sh`.
