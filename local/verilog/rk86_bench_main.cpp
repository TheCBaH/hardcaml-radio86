// Replays a stimulus of Rk86.Sim into the emitted rk86_top under Verilator and writes the
// waveform of the run. As in Cyclesim, the RAM image first goes in through the loader under RESET,
// unrecorded. A master clock is dumped twice: before its rising edge, with its inputs applied (the
// sample), and after it. The waveform starts at the second clock: Vcd.wrap's starts with the clock
// high, so an observation of it has no sample of the first. With +clock0 it starts at the first, the
// first under RESET, as a producer of a sample stream (rk86_engine) does.
//   rk86_bench +stim=FILE +vcd=FILE +image=FILE [+clock0]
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

void die(const std::string& what) {
    std::fprintf(stderr, "rk86_bench: %s\n", what.c_str());
    std::exit(2);
}

struct Change {
    unsigned long cycle;
    std::string port;
    unsigned long long value;
};

void apply(Vrk86_top& top, const Change& c) {
    const std::string& p = c.port;
    if (p == "rst_in") top.rst_in = c.value;
    else if (p == "ready") top.ready = c.value;
    else if (p == "hold") top.hold = c.value;
    else if (p == "drq") top.drq = c.value;
    else if (p == "owner_dma") top.owner_dma = c.value;
    else if (p == "dma_a") top.dma_a = c.value;
    else if (p == "dma_dout") top.dma_dout = c.value;
    else if (p == "dma_read") top.dma_read = c.value;
    else if (p == "dma_write") top.dma_write = c.value;
    else if (p == "dma_xfer") top.dma_xfer = c.value;
    else if (p == "keys") top.keys = c.value;
    else if (p == "modifiers") top.modifiers = c.value;
    else if (p == "tape_in") top.tape_in = c.value;
    else die("stimulus names an unknown port " + p);
}

}  // namespace

int main(int argc, char** argv) {
    VerilatedContext ctx;
    ctx.commandArgs(argc, argv);
    ctx.traceEverOn(true);
    auto argument = [&](const std::string& name) {
        const std::string match = ctx.commandArgsPlusMatch((name + "=").c_str());
        if (match.empty()) die("+" + name + "=FILE is needed");
        return match.substr(name.size() + 2);
    };

    std::ifstream image_file(argument("image"), std::ios::binary);
    if (!image_file) die("cannot open the image");
    const std::vector<char> image{std::istreambuf_iterator<char>(image_file), {}};
    if (image.size() != 0x8000) die("the image is not of the whole RAM");

    std::ifstream stim(argument("stim"));
    if (!stim) die("cannot open the stimulus");
    std::vector<Change> changes;
    unsigned long cycles = 0;
    Change c;
    while (stim >> std::dec >> c.cycle >> c.port >> std::hex >> c.value) {
        if (c.port == "end") cycles = c.cycle;
        else changes.push_back(c);
    }
    if (cycles == 0) die("the stimulus has no end line");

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

    const bool clock0 = !std::string(ctx.commandArgsPlusMatch("clock0")).empty();
    VerilatedVcdC vcd;
    top.trace(&vcd, 1);
    vcd.open(argument("vcd").c_str());
    if (!vcd.isOpen()) die("cannot write the waveform");
    auto next = changes.begin();
    for (unsigned long k = 0; k < cycles; k++) {
        for (; next != changes.end() && next->cycle == k; ++next) apply(top, *next);
        settle();
        if (k > 0 || clock0) vcd.dump(2 * k);
        edge();
        if (k > 0 || clock0) vcd.dump(2 * k + 1);
    }
    vcd.close();
    top.final();
    return 0;
}
