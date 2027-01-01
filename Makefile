OPAM_EXEC = opam exec --
DUNE = $(OPAM_EXEC) dune
RETROCPU ?= .retrocpu
FETCH = scripts/retrocpu-fetch.sh
RIVET_TOOL = scripts/rivet-tool.sh
SEEDS ?= 24
UNITS ?= 150

.PHONY: deps versions build test test-observatory test-vm80a test-local test-workloads test-float53 decode-bench workloads-vm80a fmt fmt-check fetch observe-test rtl-test verilog-test exerciser-test synth-stat lockstep-test rtl-lockstep-test pin-check signals-check stage-uploads rom-scan rk86-test rk86-verilog-test rk86-long-test rk86-bounded-test rk86-ref-test rk86-engine-test rk86-oracle-test rk86-loadable-test web-wasm web-callscript web-node-test web-bench web-check web-site web-site-check web-e2e allowlist-check ci clean

deps:
	opam install . --deps-only --with-test -y

versions:
	$(OPAM_EXEC) ocamlfind ocamlopt -version
	$(DUNE) --version
	$(OPAM_EXEC) ocamlfind list 2>/dev/null | grep -E '^(hwfrp|hardcaml|rivet|ovcd|fst|unlz4|err_trace|jsont|ocamlformat)[. ]' || true

build:
	$(DUNE) build

test:
	$(DUNE) build @runtest

# Every dune test with the float clock of the JavaScript builds as the native one.
test-float53:
	$(DUNE) build @runtest --profile float53 --build-dir _build-float53

# The CPU time to read and decode a recorded stream of each tier, to compare two builds of the decoder on the
# same files: BENCH_FILE names them.
BENCH_FILE ?= /tmp/rk86-decode

decode-bench:
	TMPDIR="$${TMPDIR:-/tmp}" $(DUNE) exec --no-print-directory --profile release --build-dir _build-release -- \
	  local/rk86/engine/bench/decode_bench.exe $(BENCH_FILE)

# The unit tests of one part: the common observatory, the third-party RTL, the locally generated RTL.
test-observatory:
	$(DUNE) build @observatory/runtest

test-vm80a:
	$(DUNE) build @thirdparty/runtest

test-local:
	$(DUNE) build @local/runtest

# The math workloads (OCaml oracles, ports, fixtures) in Rivet's model; on the Hardcaml core they are in test-local.
test-workloads:
	$(DUNE) build @workloads/runtest

# The Radio-86RK around the core: its unit tests.
rk86-test:
	$(DUNE) build @local/rk86/runtest

# The same images on the released vm80a_sim: final RAM and T-states equal the model's.
workloads-vm80a: build
	thirdparty/vm80a/scripts/workloads.sh "$$($(FETCH) $(RETROCPU))"

fmt:
	$(DUNE) build @fmt --auto-promote

fmt-check:
	$(DUNE) build @fmt

# The pinned retrocpu-tools release (vm80a_sim and the exercisers), verified by SHA-256.
fetch:
	$(FETCH) $(RETROCPU)

# Runs the released vm80a_sim and observes its FSTs.
observe-test: build
	thirdparty/vm80a/scripts/observe-test.sh "$$($(FETCH) $(RETROCPU))"

# The Hardcaml core in Cyclesim on the fixtures, read back with hwfrp.
rtl-test: build
	local/scripts/rtl-test.sh "$$($(FETCH) $(RETROCPU))"

# The emitted Verilog under Icarus Verilog, cycle by cycle against Cyclesim.
verilog-test: build
	local/scripts/verilog-test.sh "$$($(FETCH) $(RETROCPU))"

# Every signal registry (the two i8080 manifests, the RK86 bindings) against a waveform of its producer.
signals-check: build
	local/scripts/signals-check.sh "$$($(FETCH) $(RETROCPU))"

# The emitted Verilog of the RK86 under Verilator against Cyclesim.
rk86-verilog-test: build
	local/scripts/rk86-verilog-test.sh

# Long runs of the RK86 under Verilator, over the RAM images and typed keys of cases, for a number of CRTC
# fields: the last one must be the screen of Cyclesim's run.
rk86-long-test: build
	local/scripts/rk86-verilator.sh

# The peak memory of observing, exporting, replaying and running in lockstep the waveform of a long run:
# about a gigabyte of scratch space, so not part of ci.
rk86-bounded-test: build
	local/scripts/rk86-bounded-test.sh

# MAME's radio86 over the RK86 cases, headless (the image's mame package), and the RTL's runs of the
# same cases compared with them: a few minutes of every core, so not part of ci.
rk86-ref-test: build
	local/scripts/rk86-mame-audit-test.sh
	local/scripts/rk86-mame.sh
	local/scripts/rk86-compare.sh

RK86_ROOT := $(abspath $(or $(RK86_OUT),out))

# The native engines (hardcaml_c, hardcaml_verilator): their failure path, parity with Cyclesim and a
# benchmark of 16 M clocks per engine and tier, whose summaries are checked. Over five minutes, so not part of
# ci (a step of rk86.yml). They build under the private output tree: TMPDIR must be there before dune starts,
# and the tests find the same root.
rk86-engine-test: export RK86_OUT = $(RK86_ROOT)
rk86-engine-test: export TMPDIR = $(RK86_ROOT)/rk86/private/tmp
rk86-engine-test:
	mkdir -p $(TMPDIR)
	$(DUNE) build @local/rk86/engine/slow/rk86_engine_slow

# The two games launched as rk86-js's screenshot tool launches them, their screens at 6 s and 12 s against
# its goldens (the submodule is read at run time): about two minutes, a step of rk86.yml.
rk86-oracle-test: export RK86_OUT = $(RK86_ROOT)
rk86-oracle-test: export TMPDIR = $(RK86_ROOT)/rk86/private/tmp
rk86-oracle-test: build
	mkdir -p $(TMPDIR)
	$(DUNE) exec --no-print-directory -- local/rk86/engine/slow/engine_slow.exe --oracle

# The loadable-ROM build of the machine, which is not shipped (design D7): the stub's checks of the ROMs, the
# call scripts against the shipped build, and the video path's dots through RESET and a tape. A step of
# rk86.yml.
rk86-loadable-test: export RK86_OUT = $(RK86_ROOT)
rk86-loadable-test:
	local/scripts/rk86-loadable-test.sh

# The batched engine as a WebAssembly module, _build/web/rk86.mjs (emcc and node of the image).
web-wasm:
	local/scripts/web-wasm.sh

# Call scripts: every operation of the engine's C ABI, the native library against the WebAssembly module
# under Node.
web-callscript: export RK86_OUT = $(RK86_ROOT)
web-callscript: web-wasm
	local/scripts/web-callscript.sh

# The Node tests of the WebAssembly engine: its shim, and its adapters under js_of_ocaml and Melange against
# the native batched engine.
web-node-test: export RK86_OUT = $(RK86_ROOT)
web-node-test: web-wasm
	local/scripts/web-node-test.sh

# The throughput of the engine, its decoding and the console's loop under each build, and the size of the two
# JavaScript builds: figures, with no threshold.
web-bench: export RK86_OUT = $(RK86_ROOT)
web-bench: web-wasm
	local/scripts/web-bench.sh

# The consumer of the pure libraries, natively and under node as js_of_ocaml and Melange build it: one output.
web-check:
	local/scripts/web-check.sh

# The site of the web console, _build/web/site, and the check of what of it may be published.
web-site: web-wasm
	local/scripts/web-site.sh

web-site-check:
	local/scripts/web-site-check.sh

# The site in headless Chromium, and its exported session replayed natively.
web-e2e: export RK86_OUT = $(RK86_ROOT)
web-e2e: web-site
	local/scripts/web-e2e.sh

# The speed of two commits' builds of the console, each as SHA:MODE (web-variant.sh), against each other: over
# half an hour of a quiet machine, so a job of web.yml that is only dispatched. Run make web-site first.
web-compare: export RK86_OUT = $(RK86_ROOT)
web-compare:
	local/scripts/web-compare.sh "$(BASELINE)" "$(CANDIDATE)" $(PAIRS)

# The closure of each pure library holds nothing native.
allowlist-check:
	local/scripts/allowlist-check.sh

# 8080EX1 on the emitted Verilog under Verilator: about half an hour of one core, so not part of ci.
exerciser-test: build
	local/scripts/exerciser-test.sh "$$($(FETCH) $(RETROCPU))"

# yosys figures of the emitted Verilog.
synth-stat: build
	local/scripts/synth-stat.sh

# Rivet's seeded programs (i8080_tool built from the pinned Rivet commit) under vm80a_sim,
# in lockstep with the model; a planted model bug must be caught.
lockstep-test: build
	thirdparty/vm80a/scripts/lockstep-programs.sh "$$($(FETCH) $(RETROCPU))" "$$($(RIVET_TOOL))" $(SEEDS) $(UNITS)
	thirdparty/vm80a/scripts/lockstep-programs.sh "$$($(FETCH) $(RETROCPU))" "$$($(RIVET_TOOL))" $(SEEDS) $(UNITS) ult

# The same seeded programs on the Hardcaml core, in lockstep with the model.
rtl-lockstep-test: build
	local/scripts/lockstep-programs.sh "$$($(FETCH) $(RETROCPU))" "$$($(RIVET_TOOL))" $(SEEDS) $(UNITS)
	local/scripts/lockstep-programs.sh "$$($(FETCH) $(RETROCPU))" "$$($(RIVET_TOOL))" $(SEEDS) $(UNITS) ult

# What CI publishes: out/upload, the allowlisted CPU artifacts, each passed by rom-scan.
stage-uploads:
	local/scripts/stage-uploads.sh

# The backstop over the published files: no bytes of the RK86 monitor or font.
rom-scan:
	local/scripts/summary-check.sh
	local/scripts/rom-scan.sh out/upload

# The Rivet and err_trace pins are named in several places.
pin-check:
	scripts/pin-check.sh

ci: fmt-check build test rk86-test rk86-verilog-test rk86-long-test pin-check allowlist-check signals-check workloads-vm80a rtl-test verilog-test observe-test lockstep-test rtl-lockstep-test stage-uploads rom-scan

clean:
	$(DUNE) clean
