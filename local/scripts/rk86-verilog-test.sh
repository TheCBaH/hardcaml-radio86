#!/bin/sh
# The emitted Verilog of the RK86 under Verilator against Cyclesim: the boot to the monitor prompt and
# two settled frames, with the CRTC fed by the DMA controller; a RAM image loaded through the loader,
# read back before the CPU writes and after a RESET; and the status read that waits on READY while a
# second master takes the bus. Cyclesim records the inputs it applied and the Verilator bench replays
# them over the same RAM image. Both waveforms are observed through their bindings, exported and
# replayed, and their events, commit streams, monitor reads, DMA bytes by row, displayed fields,
# status reads and CPU registers must be identical. The console's Cyclesim engine runs the first of
# them too, and its sample stream must give the events of the Verilator waveform. The analyzer's
# models and screens of the boot must show the displayed field as fed and as the video RAM holds it.
# Everything written holds ROM bytes: it stays under out/rk86/private, and only counts and verdicts
# are printed.
# usage: rk86-verilog-test.sh
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
out=$root/out/rk86/private/verilator
run="opam exec -- dune exec --no-print-directory --"
cd "$root"
bench=$(local/scripts/rk86-verilator-build.sh "$out")

parity() { # directory, further options
    dir=$1
    shift
    $run rk86_observe parity --binding top --trace "$dir/cyclesim.vcd" \
        --other-binding top-verilator --other "$dir/verilator.vcd" "$@"
}
preload() { # directory, simulator, binding, image
    $run rk86_observe preload --binding "$3" --trace "$1/$2.vcd" --image "$4"
}

for scenario in boot-frames preload-survives-reset status-read-ready-grant; do
    d=$out/$scenario
    rm -rf "${d:?}"
    mkdir -p "$d"
    echo "rk86-verilog-test: $scenario"
    $run rk86_run run --scenario "$scenario" --vcd "$d/cyclesim.vcd" --stim-out "$d/stim.txt" \
        --ram-out "$d/ram.bin"
    "$bench" "+stim=$d/stim.txt" "+image=$d/ram.bin" "+vcd=$d/verilator.vcd"
    # an export holds a copy of its waveform: one at a time
    for side in cyclesim:top verilator:top-verilator; do
        sim=${side%:*}
        $run rk86_observe observe --binding "${side#*:}" --trace "$d/$sim.vcd" \
            --export "$d/$sim.export"
        $run rk86_observe replay "$d/$sim.export"
        rm -r "${d:?}/$sim.export"
    done
    case $scenario in
    boot-frames)
        parity "$d" --settled 2
        # a waveform that starts at the first clock, as the engine's stream does
        "$bench" "+stim=$d/stim.txt" "+image=$d/ram.bin" "+vcd=$d/verilator0.vcd" +clock0
        $run ./local/rk86/engine/check/stream_check.exe --stim "$d/stim.txt" --image "$d/ram.bin" \
            --vcd "$d/verilator0.vcd"
        # and it does fail: a run that ends sooner
        { grep -v ' end 0$' "$d/stim.txt"; echo "1000000 end 0"; } > "$d/short.txt"
        if $run ./local/rk86/engine/check/stream_check.exe --stim "$d/short.txt" \
            --image "$d/ram.bin" --vcd "$d/verilator0.vcd" > "$d/short.out"; then
            echo "rk86-verilog-test: a shorter engine run was accepted" >&2
            exit 1
        fi
        grep -q 'which differ from event' "$d/short.out"
        rm "$d/verilator0.vcd"
        # the commands of the analyzer on a waveform file; their output holds screens
        $run rk86_observe observe --binding top --trace "$d/cyclesim.vcd" --ram "$d/ram.bin" \
            --out "$d/models"
        grep ' check: ' "$d/models/models.txt" | tail -n 1 |
            grep -q ' 30 rows, 30 as fed, 0 explained, 0 mismatched$'
        $run rk86_observe screen --binding top --trace "$d/cyclesim.vcd" --at frame:8 \
            > "$d/screen.txt"
        $run rk86_observe screen --binding top --trace "$d/cyclesim.vcd" --ram "$d/ram.bin" \
            --at 2880000 --vram > "$d/vram.txt"
        test "$(wc -l < "$d/screen.txt")" -ge 31
        test "$(wc -l < "$d/vram.txt")" = 30
        # the monitor writes no attribute: the screen is the video RAM
        sed -n 2,31p "$d/screen.txt" | cmp - "$d/vram.txt"
        rm -r "${d:?}/models"
        # the waveforms of this run are large
        rm "${d:?}/cyclesim.vcd" "${d:?}/verilator.vcd"
        ;;
    preload-survives-reset)
        parity "$d"
        preload "$d" cyclesim top "$d/ram.bin"
        preload "$d" verilator top-verilator "$d/ram.bin"
        ;;
    *) parity "$d" ;;
    esac
done

# the checks do fail: an image that differs from the one loaded at 1000, which the second master reads
d=$out/preload-survives-reset
cp "$d/ram.bin" "$d/planted.bin"
printf '\000' | dd of="$d/planted.bin" bs=1 seek=4096 conv=notrunc 2> /dev/null
if preload "$d" verilator top-verilator "$d/planted.bin" > "$d/planted.txt"; then
    echo "rk86-verilog-test: a wrong RAM image was accepted" >&2
    exit 1
fi
grep -q '; 2 not as the image' "$d/planted.txt"
# and the same inputs over a RAM image whose byte at 2000, which the second master reads, is changed
d=$out/status-read-ready-grant
cp "$d/ram.bin" "$d/planted.bin"
printf '\001' | dd of="$d/planted.bin" bs=1 seek=8192 conv=notrunc 2> /dev/null
"$bench" "+stim=$d/stim.txt" "+image=$d/planted.bin" "+vcd=$d/verilator.vcd"
if parity "$d" > "$d/planted.txt"; then
    echo "rk86-verilog-test: a changed RAM image was not noticed" >&2
    exit 1
fi
grep -q '^commit stream: DIFFER' "$d/planted.txt"
rm "${out:?}"/*/*.vcd
echo "rk86-verilog-test: ok"
