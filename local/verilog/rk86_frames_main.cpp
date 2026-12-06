// Runs the emitted rk86_top under Verilator for a number of CRTC fields, without a waveform. As in
// Cyclesim the RAM image first goes in through the loader under RESET; RESET then falls after 4
// master clocks. The keys follow a script of lines "<cpu clock> <keys hex> <modifiers hex>", the
// clocks counted from the monitor's first wait for a key (the fetch of FE63, monitor.sym): from
// each line on, those keys are down. Each field the CRTC finishes scanning is written as one byte per
// cell, 78 by 30 of them, the character code, FF where the cell was not scanned. A run holds ROM
// bytes and screens: keep what it writes private.
//   rk86_frames +image=FILE +frames=N [+keys=FILE] [+dump=FILE] [+screen=FILE] [+vcd=FILE]
// +screen is the last field in the text of rk86_run reference's .rtl.sel files. +vcd writes the
// waveform as rk86_bench does, whose layout the "top-verilator" binding reads: a master clock is
// dumped twice, before its rising edge with its inputs applied and after it, from the second clock.
#include <sys/resource.h>

#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <fstream>
#include <iterator>
#include <string>
#include <vector>

#include "Vrk86_top.h"
#include "verilated.h"
#include "verilated_vcd_c.h"

namespace {

constexpr unsigned columns = 78, rows = 30;
constexpr unsigned long entry_getc = 0xfe63;
constexpr unsigned reset_clocks = 4;

void die(const std::string& what) {
    std::fprintf(stderr, "rk86_frames: %s\n", what.c_str());
    std::exit(2);
}

struct Keys {
    unsigned long n;
    unsigned long long keys;
    unsigned modifiers;
};

}  // namespace

int main(int argc, char** argv) {
    VerilatedContext ctx;
    ctx.commandArgs(argc, argv);
    auto argument = [&](const std::string& name, bool needed = true) {
        const std::string match = ctx.commandArgsPlusMatch((name + "=").c_str());
        if (match.empty() && needed) die("+" + name + "=VALUE is needed");
        return match.empty() ? match : match.substr(name.size() + 2);
    };

    std::ifstream image_file(argument("image"), std::ios::binary);
    if (!image_file) die("cannot open the image");
    const std::vector<char> image{std::istreambuf_iterator<char>(image_file), {}};
    if (image.size() != 0x8000) die("the image is not of the whole RAM");
    const unsigned long frames = std::stoul(argument("frames"));

    std::vector<Keys> script;
    if (const std::string file = argument("keys", false); !file.empty()) {
        std::ifstream in(file);
        if (!in) die("cannot open the key script");
        Keys k;
        while (in >> std::dec >> k.n >> std::hex >> k.keys >> k.modifiers) script.push_back(k);
    }
    std::ofstream dump;
    if (const std::string file = argument("dump", false); !file.empty()) {
        dump.open(file, std::ios::binary);
        if (!dump) die("cannot write the dump");
    }
    const std::string screen_file = argument("screen", false);
    const std::string vcd_file = argument("vcd", false);
    if (!vcd_file.empty()) ctx.traceEverOn(true);

    Vrk86_top top{&ctx};
    auto edge = [&] {
        top.clock = 1;
        top.eval();
    };
    auto settle = [&] {
        top.clock = 0;
        top.eval();
    };
    top.rst_in = 1;
    top.ready = 1;
    top.tape_in = 1;
    top.load_en = 1;
    for (unsigned a = 0; a < image.size(); a++) {
        top.load_addr = a;
        top.load_data = static_cast<unsigned char>(image[a]);
        settle();
        edge();
    }
    top.load_en = 0;
    top.load_addr = 0;
    top.load_data = 0;

    VerilatedVcdC vcd;
    if (!vcd_file.empty()) {
        top.trace(&vcd, 1);
        vcd.open(vcd_file.c_str());
        if (!vcd.isOpen()) die("cannot write the waveform");
    }
    const auto start = std::chrono::steady_clock::now();
    std::vector<unsigned char> current(columns * rows, 0xff), last;
    long field = -1;
    unsigned long done = 0, cycles = 0, tstates = 0, waiting = 0, distinct = 0, changed = 0;
    bool armed = false;
    auto finish = [&] {
        if (!last.empty() && current == last) return;
        distinct++;
        changed = done;
    };
    while (done < frames) {
        if (cycles == reset_clocks) top.rst_in = 0;
        settle();
        if (vcd.isOpen() && cycles > 0) vcd.dump(2 * cycles);
        cycles++;
        if (top.obs_tick && !top.rst_in) {
            tstates++;
            if (!armed && top.sync && top.dout == 0xa2 && top.a == entry_getc) {
                armed = true;
                waiting = tstates;
            }
            if (armed) {
                const Keys* held = nullptr;
                for (const Keys& k : script)
                    if (k.n + waiting <= tstates) held = &k;
                top.keys = held ? held->keys : 0;
                top.modifiers = held ? held->modifiers : 0;
            }
        }
        if (top.obs_scan_strobe && top.obs_scan_line == 1 && top.obs_scan_row < rows &&
            top.obs_scan_column < columns) {
            if (field >= 0 && top.obs_scan_field != static_cast<unsigned>(field)) {
                done++;
                finish();
                if (dump.is_open()) dump.write(reinterpret_cast<char*>(current.data()), current.size());
                last = current;
                std::fill(current.begin(), current.end(), 0xff);
            }
            field = top.obs_scan_field;
            current[top.obs_scan_row * columns + top.obs_scan_column] = top.obs_scan_char;
        }
        edge();
        if (vcd.isOpen() && cycles > 1) vcd.dump(2 * (cycles - 1) + 1);
    }
    if (vcd.isOpen()) vcd.close();
    const double seconds =
        std::chrono::duration<double>(std::chrono::steady_clock::now() - start).count();

    if (!screen_file.empty()) {
        std::ofstream out(screen_file);
        if (!out) die("cannot write the screen");
        for (unsigned r = 0; r < rows; r++) {
            for (unsigned c = 0; c < columns; c++) {
                const unsigned v = last[r * columns + c];
                out << (c ? " " : "") << (v == 0xff ? -1 : static_cast<int>(v));
            }
            out << "\n";
        }
    }
    rusage usage;
    getrusage(RUSAGE_SELF, &usage);
    std::printf(
        "%lu fields, %lu master clocks, %lu CPU clocks, the monitor waits for a key from %lu, "
        "%lu different fields, the last change in field %lu, %.1f s, %.2f M clocks/s, peak RSS "
        "%ld KiB\n",
        done, cycles, tstates, waiting, distinct, changed, seconds, cycles / seconds / 1e6,
        usage.ru_maxrss);
    top.final();
    return 0;
}
