// The simulation build of rk86_top with an idle bench (Rk86.Top.circuit_loaded) under Verilator as a producer of rk86-samples/2
// batches, for rk86_engine_batched. It does what Rk86_engine.Cyclesim_api and Rk86_engine.Producer do
// with a Cyclesim-API simulation, but steps, applies the scheduled actions, tags and encodes in C++:
// one call per batch.
//
// A master clock is: the actions due at it are applied, RESET falls at its release clock, the
// outputs settle with the clock low (the sample: their values before the rising edge, with the
// inputs applied), the tier decides whether to send them, and the rising edge follows.
//
// Actions are queued with the clock they apply at and carry a kind: Keys, Reset, or Load of a staged
// image. A Reset or Load opens a RESET window as Rk86_engine.Session.Schedule has it (RESET high from the
// clock the action applies at; a load writes byte k of its image on the clock k after it, and RESET falls
// 4 clocks after the last), with the keyboard zeroed from its first clock.
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <deque>
#include <string>
#include <vector>

#include "Vrk86_top.h"
#include "Vrk86_top___024root.h"
#include "verilated.h"

// rk86_rom_bytes: the monitor, generated at build time from Rk86.Roms.monitor. A loadable build
// (RK86_LOADABLE) has none of the ROMs' bytes: the header holds their SHA-1 only, and the monitor and
// the font come in at rk86_create.
#include "rk86_rom.h"

#define RK86_JOIN_(a, b) a##b
#define RK86_JOIN(a, b) RK86_JOIN_(a, b)

#ifndef RK86_RAM
#error "RK86_RAM: the name of the RAM in the model"
#endif

#ifdef RK86_LOADABLE
#if !defined(RK86_MONITOR) || !defined(RK86_FONT)
#error "RK86_MONITOR, RK86_FONT: the names of the ROMs in the model"
#endif
#endif

namespace {

// role, port of rk86_top, width: the order of Rk86_observe.Samples.roles Full
#define RK86_ROLES(X)                                                                          \
    X(tick, obs_tick, 1) X(rst_in, rst_in, 1) X(a, a, 16) X(dout, dout, 8)                     \
    X(dout_en, dout_en, 1) X(di, obs_cpu_di, 8) X(sync, sync, 1) X(dbin, dbin, 1)              \
    X(wr_n, wr_n, 1) X(wait, wait_, 1) X(hlda, hlda, 1) X(inte, inte, 1)                       \
    X(ready, obs_ready, 1) X(hold, obs_hold, 1) X(int_req, obs_int, 1) X(acc, acc, 8)          \
    X(bc, bc, 16) X(de, de, 16) X(hl, hl, 16) X(sp, sp, 16) X(pc, pc, 16) X(wz, wz, 16)        \
    X(z, z, 1) X(s, s, 1) X(p, p, 1) X(c, c, 1) X(ac, ac, 1) X(bus_commit, bus_commit, 1)      \
    X(bus_write, bus_write, 1) X(bus_addr, bus_addr, 16) X(bus_data, bus_data, 8)              \
    X(bus_owner, bus_owner, 1) X(ppi_read, obs_ppi_read, 1) X(ppi_write, obs_ppi_write, 1)     \
    X(ppi_pa, obs_ppi_pa, 8) X(ppi_pb, obs_ppi_pb, 8) X(ppi_pc, obs_ppi_pc, 8)                 \
    X(hrq, obs_hrq, 1) X(dack, obs_dack, 4) X(tc, obs_tc, 1) X(drq, obs_drq, 1)                \
    X(scan, obs_scan_strobe, 1) X(scan_field, obs_scan_field, 16)                              \
    X(scan_row, obs_scan_row, 7) X(scan_line, obs_scan_line, 4)                                \
    X(scan_column, obs_scan_column, 8) X(scan_char, obs_scan_char, 7)                          \
    X(scan_attr, obs_scan_attr, 6) X(scan_vsp, obs_scan_vsp, 1) X(scan_lten, obs_scan_lten, 1) \
    X(scan_rvv, obs_scan_rvv, 1) X(scan_hlgt, obs_scan_hlgt, 1)                                \
    X(scan_cursor, obs_scan_cursor, 1) X(fill_buf, obs_fill_buf, 1)                            \
    X(fill_field, obs_fill_field, 16) X(fill_row, obs_fill_row, 7) X(frame, obs_frame, 1)      \
    X(underrun, obs_underrun, 1) X(unsupported, unsupported, 4)

enum Role : int {
#define X(role, port, width) r_##role,
    RK86_ROLES(X)
#undef X
        roles
};

constexpr int widths[roles] = {
#define X(role, port, width) width,
    RK86_ROLES(X)
#undef X
};

const std::string role_list = [] {
    std::string s;
#define X(role, port, width) s += std::string(s.empty() ? "" : ",") + #role + ":" + #width;
    RK86_ROLES(X)
#undef X
    return s;
}();

constexpr unsigned reset_clocks = 4;
constexpr unsigned ram_words = 0x8000;
constexpr unsigned rom_words = 0x800;
#ifdef RK86_LOADABLE
constexpr unsigned font_words = 0x400;
constexpr unsigned font_base = 0x10000;  // where rk86_rom reads the font
// Emu80's file has E0 at 090 where the monitor has F0 (PROVENANCE.md)
constexpr unsigned patched = 0x90;
#else
static_assert(sizeof rk86_rom_bytes == rom_words, "the monitor is 2 KiB");
#endif

#ifdef RK86_LOADABLE
std::string sha1_hex(const uint8_t* data, size_t length) {
    uint32_t h[5] = {0x67452301, 0xefcdab89, 0x98badcfe, 0x10325476, 0xc3d2e1f0};
    std::vector<uint8_t> m(data, data + length);
    m.push_back(0x80);
    while (m.size() % 64 != 56) m.push_back(0);
    const uint64_t bits = static_cast<uint64_t>(length) * 8;
    for (int i = 7; i >= 0; i--) m.push_back(static_cast<uint8_t>(bits >> (8 * i)));
    const auto rotl = [](uint32_t x, int n) { return (x << n) | (x >> (32 - n)); };
    for (size_t block = 0; block < m.size(); block += 64) {
        uint32_t w[80];
        for (int i = 0; i < 16; i++)
            w[i] = uint32_t(m[block + 4 * i]) << 24 | uint32_t(m[block + 4 * i + 1]) << 16 |
                   uint32_t(m[block + 4 * i + 2]) << 8 | m[block + 4 * i + 3];
        for (int i = 16; i < 80; i++) w[i] = rotl(w[i - 3] ^ w[i - 8] ^ w[i - 14] ^ w[i - 16], 1);
        uint32_t a = h[0], b = h[1], c = h[2], d = h[3], e = h[4];
        for (int i = 0; i < 80; i++) {
            const uint32_t f = i < 20   ? (b & c) | (~b & d)
                               : i < 40 || i >= 60 ? b ^ c ^ d
                                                   : (b & c) | (b & d) | (c & d);
            const uint32_t k =
                i < 20 ? 0x5a827999 : i < 40 ? 0x6ed9eba1 : i < 60 ? 0x8f1bbcdc : 0xca62c1d6;
            const uint32_t t = rotl(a, 5) + f + e + k + w[i];
            e = d;
            d = c;
            c = rotl(b, 30);
            b = a;
            a = t;
        }
        h[0] += a; h[1] += b; h[2] += c; h[3] += d; h[4] += e;
    }
    char text[41];
    for (int i = 0; i < 5; i++) std::snprintf(text + 8 * i, 9, "%08x", h[i]);
    return text;
}

// the monitor as the model holds it: Emu80's file with its byte restored, or MAME's, which is that
bool restored_monitor(std::vector<uint8_t>& monitor) {
    const std::string digest = sha1_hex(monitor.data(), monitor.size());
    if (digest == rk86_monitor_file_sha1) {
        if (monitor[patched] != 0xe0) return false;
        monitor[patched] = 0xf0;
        return sha1_hex(monitor.data(), monitor.size()) == rk86_monitor_sha1;
    }
    return digest == rk86_monitor_sha1;
}
#endif

// the tags of Rk86_observe.Samples
enum Tag : unsigned { scan_tag = 1, frame_tag = 2, underrun_tag = 4, fill_tag = 8, ppi_tag = 16,
                      reset_tag = 32, fetch_tag = 64, unsupported_tag = 128 };

// the entry kinds of the wire format, and the kinds of its markers
enum : unsigned { k_record = 0, k_marker = 1, k_end = 2, m_keys = 0, m_reset = 1, m_load_start = 2,
                  m_load_done = 3 };

// the bits of a stop mask and of the hits, Rk86_session.Stop.bit
enum Stop : int { stop_fetch = 1, stop_ppi_read = 2, stop_accepted = 4, stop_break = 8,
                  stop_tick = 16, stop_frame = 32 };

// the opcode fetch in progress: from its SYNC to the tick that accepts it
enum Phase : int { f_idle, f_latched, f_dbin_seen };

struct Action {
    int64_t cycle;
    int kind;  // 0: Keys (a: the keys, b: the modifiers), 1: Reset, 2: Load (a: the staged image)
    int64_t a, b;
};

// the RESET window being run: a load writes its image on the clocks from [start]
struct Window {
    uint64_t start = 0, release = reset_clocks;
    int image = -1;  // the staged image of a load
};

struct Engine {
    VerilatedContext ctx;
    // threads() is fatal once the model exists; the default starts an idle pool
    Vrk86_top top{(ctx.threads(1), &ctx)};
    bool console = false;
    bool skip = false;  // pass over the quiet clocks, in the console tier
    std::vector<int> keep;
    std::vector<uint16_t> watch;
    std::vector<uint8_t> breaks = std::vector<uint8_t>(0x10000);
    std::deque<Action> actions;
    std::vector<std::vector<uint8_t>> images;  // staged, for the loads
    std::vector<std::string> digests;
    Window window;
    bool windowed = true;  // the cold boot is a RESET window
    std::vector<uint8_t> out;
    uint64_t cycle = 0;
    uint64_t start = 0, prev = 0;
    bool recorded = false, started = false;
    bool force = false;  // send the next clock whatever the tier's rules
    uint64_t last[roles] = {};
    uint64_t d[roles] = {};
    bool fetched = false, ppi_read = false;
    Phase fphase = f_idle;
    uint16_t faddr = 0;
    int fired = 0, hits = 0;  // the stops of the last clock, and of the last run's mask
    bool dirty = true;  // an input changed since the last eval

    void varint(uint64_t n) {
        while (n >= 0x80) {
            out.push_back(static_cast<uint8_t>(n | 0x80));
            n >>= 7;
        }
        out.push_back(static_cast<uint8_t>(n));
    }

    uint64_t place(uint64_t at, bool record) {
        const uint64_t delta = at - prev;
        prev = at;
        recorded = record;
        return delta;
    }

    void settle() {
        top.clock = 0;
        top.eval();
        dirty = false;
    }

    // The clock goes low for the sample. Verilator re-runs all the logic of the inputs in each eval and
    // the outputs the last edge left are the sample when no input changed, so that eval is skipped and
    // the edge detector is told the clock was low.
    void sample_point() {
        if (dirty) {
            settle();
        } else {
            top.clock = 0;
            top.rootp->__Vtrigprevexpr___TOP__clock__0 = 0;
        }
    }
    void edge() {
        top.clock = 1;
        top.eval();
    }

    // the RAM goes in through the loader under RESET, as Rk86.Sim.load does it
    void load(const uint8_t* image) {
        top.rst_in = 1;
        top.tape_in = 1;
        top.load_en = 1;
        for (unsigned a = 0; a < ram_words; a++) {
            top.load_addr = a;
            top.load_data = image[a];
            settle();
            edge();
        }
        top.load_en = 0;
        top.load_addr = 0;
        top.load_data = 0;
        dirty = true;
    }

#ifdef RK86_LOADABLE
    // the monitor and the font through the ROM loader, under RESET and before the RAM: no font is zeros
    void load_roms(const std::vector<uint8_t>& monitor, const uint8_t* font) {
        top.rst_in = 1;
        top.tape_in = 1;
        top.rom_en = 1;
        for (unsigned sel = 0; sel < 2; sel++) {
            top.rom_sel = sel;
            for (unsigned a = 0; a < (sel ? font_words : rom_words); a++) {
                top.rom_addr = a;
                top.rom_data = sel ? (font ? font[a] : 0) : monitor[a];
                settle();
                edge();
            }
        }
        top.rom_en = 0;
        top.rom_sel = 0;
        top.rom_addr = 0;
        top.rom_data = 0;
        dirty = true;
    }
#endif

    void text(const std::string& s) {
        varint(s.size());
        out.insert(out.end(), s.begin(), s.end());
    }

    void marker(uint64_t at, unsigned kind) {
        out.push_back(k_marker);
        varint(place(at, false));
        out.push_back(kind);
    }

    void set_keys(const Action& act, uint64_t keys, uint64_t modifiers) {
        dirty = true;
        top.keys = keys;
        top.modifiers = modifiers;
        marker(act.cycle, m_keys);
        varint(act.cycle);
        varint(keys);
        varint(modifiers);
    }

    // RESET rises on the clock of a Reset or Load, with the keyboard zeroed
    void open_window(const Action& act, int image) {
        window = {static_cast<uint64_t>(act.cycle),
                  static_cast<uint64_t>(act.cycle + reset_clocks + (image >= 0 ? ram_words : 0)),
                  image};
        windowed = true;
        top.rst_in = 1;
        dirty = true;
    }

    // false for a kind this engine does not do
    bool apply_action(const Action& act) {
        switch (act.kind) {
            case 0:
                set_keys(act, act.a, act.b);
                return true;
            case 1:
                marker(act.cycle, m_reset);
                set_keys(act, 0, 0);
                open_window(act, -1);
                return true;
            case 2:
                marker(act.cycle, m_load_start);
                text(digests[act.a]);
                set_keys(act, 0, 0);
                open_window(act, static_cast<int>(act.a));
                return true;
            default:
                return false;
        }
    }

    // RESET and the loader as the window has them in the clock to run
    void drive() {
        if (!windowed) return;
        if (cycle >= window.release) {
            top.rst_in = 0;
            top.load_en = 0;
            top.load_addr = 0;
            top.load_data = 0;
            dirty = true;
            if (window.image >= 0) {
                marker(cycle, m_load_done);
                text(digests[window.image]);
            }
            windowed = false;
        } else if (window.image >= 0) {
            const uint64_t k = cycle - window.start;
            const bool on = k < ram_words;
            top.load_en = on;
            top.load_addr = on ? k : 0;
            top.load_data = on ? images[window.image][k] : 0;
            dirty = true;
        }
    }

    void read() {
        int k = 0;
#define X(role, port, width) d[k++] = top.port;
        RK86_ROLES(X)
#undef X
    }

    uint64_t value(int i) const {
        switch (i) {
#define X(role, port, width) \
    case r_##role:           \
        return top.port;
            RK86_ROLES(X)
#undef X
        }
        return 0;
    }

    template <class Value>
    void record(bool scan, bool frame, bool underrun, bool fill, bool ppi, bool reset, bool fetch,
                bool unsupported, Value get) {
        out.push_back(k_record);
        varint(place(cycle, true));
        out.push_back(static_cast<uint8_t>((scan ? scan_tag : 0) | (frame ? frame_tag : 0) |
                                           (underrun ? underrun_tag : 0) | (fill ? fill_tag : 0) |
                                           (ppi ? ppi_tag : 0) | (reset ? reset_tag : 0) |
                                           (fetch ? fetch_tag : 0) |
                                           (unsupported ? unsupported_tag : 0)));
        if (fetch) {
            const uint64_t a = get(r_a);
            out.push_back(a & 0xff);
            out.push_back(a >> 8);
        }
        for (int i : keep) {
            const uint64_t v = get(i);
            for (int b = 0; b < (widths[i] + 7) / 8; b++)
                out.push_back(static_cast<uint8_t>(v >> (8 * b)));
        }
    }

    bool fetch_of(uint64_t a) const {
        for (uint16_t w : watch)
            if (w == a) return true;
        return false;
    }

    // the console tier looks at the few outputs of its rules, and at the others only to send them
    void observe_console() {
        const bool fetch = top.dout_en && top.obs_tick && top.sync && top.dout == 0xa2 && fetch_of(top.a);
        const bool scan = top.obs_scan_strobe, frame = top.obs_frame, underrun = top.obs_underrun;
        const bool read_ = top.obs_ppi_read, ppi = read_ || top.obs_ppi_write;
        const bool unsupported = top.unsupported != 0;
        const uint64_t rst = top.rst_in, fb = top.obs_fill_buf, ff = top.obs_fill_field,
                       fr = top.obs_fill_row;
        const bool reset = started && rst != last[r_rst_in];
        const bool fill = started && (fb != last[r_fill_buf] || ff != last[r_fill_field] ||
                                      fr != last[r_fill_row]);
        if (force || !started || reset || scan || frame || underrun || ppi || fetch || fill ||
            unsupported)
            record(scan, frame, underrun, fill, ppi, reset, fetch, unsupported,
                   [&](int i) { return value(i); });
        last[r_rst_in] = rst;
        last[r_fill_buf] = fb;
        last[r_fill_field] = ff;
        last[r_fill_row] = fr;
        started = true;
        fetched = fetch;
        ppi_read = read_;
    }

    void observe_full() {
        read();
        const auto high = [&](int i) { return d[i] != 0; };
        const auto differs = [&](int i) { return started && d[i] != last[i]; };
        const bool fetch =
            high(r_dout_en) && high(r_tick) && high(r_sync) && d[r_dout] == 0xa2 && fetch_of(d[r_a]);
        const bool scan = high(r_scan), frame = high(r_frame), underrun = high(r_underrun);
        const bool read_ = high(r_ppi_read), ppi = read_ || high(r_ppi_write);
        const bool unsupported = high(r_unsupported);
        const bool reset = differs(r_rst_in);
        const bool fill = differs(r_fill_buf) || differs(r_fill_field) || differs(r_fill_row);
        bool send = force || !started || reset || scan || frame || underrun || ppi || fetch ||
                    fill || unsupported || high(r_bus_commit);
        for (int i = 0; !send && i < roles; i++) send = differs(i);
        if (send)
            record(scan, frame, underrun, fill, ppi, reset, fetch, unsupported,
                   [&](int i) { return d[i]; });
        std::memcpy(last, d, sizeof d);
        started = true;
        fetched = fetch;
        ppi_read = read_;
    }

    // the fetch phase of this clock, on every clock whatever the stops: RESET and a new SYNC abandon a
    // fetch, and the first tick with DBIN low after DBIN was high accepts it, once
    int track() {
        const bool tick = top.obs_tick, dbin = top.dbin;
        int fired = (fetched ? stop_fetch : 0) | (ppi_read ? stop_ppi_read : 0) |
                    (tick ? stop_tick : 0) | (top.obs_frame ? stop_frame : 0);
        if (top.rst_in) {
            fphase = f_idle;
        } else if (tick && top.sync) {
            const bool opcode = top.dout_en && top.dout == 0xa2;
            fphase = opcode ? f_latched : f_idle;
            faddr = top.a;
        } else if (tick && fphase == f_latched && dbin) {
            fphase = f_dbin_seen;
        } else if (tick && fphase == f_dbin_seen && !dbin) {
            fphase = f_idle;
            fired |= stop_accepted | (breaks[faddr] ? stop_break : 0);
        }
        return fired;
    }

    // The clocks to pass over after this one: none if it is an enable, else those before the next one,
    // up to [room] and to the next action. They change no register but the dividers and the dot shifter
    // (Rk86 test quiet_clocks), and the console tier records nothing there, so the dividers are moved on
    // before the edge and the clocks counted. Not past a RESET window: it drives the model itself.
    uint64_t quiet(uint64_t room) {
        if (!skip || !console || windowed) return 0;
        const unsigned cpu = top.rootp->rk86_top__DOT__div9, crtc = top.rootp->rk86_top__DOT__div12;
        if (cpu == 8 || crtc == 11) return 0;
        uint64_t k = (16 - cpu) % 9;
        const uint64_t character = (22 - crtc) % 12;
        if (character < k) k = character;
        if (room < k) k = room;
        if (!actions.empty()) {
            const uint64_t at = actions.front().cycle;
            if (at < cycle + 1 + k) k = at > cycle + 1 ? at - cycle - 1 : 0;
        }
        if (k) {
            top.rootp->rk86_top__DOT__div9 = (cpu + k) % 9;
            top.rootp->rk86_top__DOT__div12 = (crtc + k) % 12;
        }
        return k;
    }

    // one clock and the quiet ones after it, at most [1 + room]: the number of clocks
    uint64_t step(uint64_t room) {
        bool acted = false;
        while (!actions.empty() && static_cast<uint64_t>(actions.front().cycle) <= cycle) {
            apply_action(actions.front());
            acted = true;
            actions.pop_front();
        }
        drive();
        sample_point();
        if (console) observe_console();
        else observe_full();
        force = false;
        fired = track();
        // The clock after an action is run. Every stop fires on an enable clock, so a run that ends at
        // one has passed over none.
        const uint64_t k = acted ? 0 : quiet(room);
        edge();
        cycle += 1 + k;
        return 1 + k;
    }

    uint64_t run(uint64_t clocks, int stop) {
        out.clear();
        varint(start);
        prev = start;
        recorded = false;
        fired = 0;
        for (uint64_t n = 0; n < clocks;) {
            n += step(clocks - n - 1);
            if (fired & stop) break;
        }
        hits = fired & stop;
        out.push_back(k_end);
        varint(cycle - prev);
        start = prev = cycle;
        recorded = false;
        return out.size();
    }
};

}  // namespace

extern "C" {

const char* rk86_roles() { return role_list.c_str(); }

// tier: 0 full, 1 console; keep: the Full index of each role the tier sends. A loadable build takes the
// 2 KiB monitor and the 1 KiB font (none: zeros), and returns null for a monitor or a font that is not
// one of the checked ones; the constant build has them in its Verilog and ignores both.
void* rk86_create(int tier, const int* keep, int nkeep, const uint16_t* watch, int nwatch,
                  const uint8_t* image, const uint8_t* monitor, const uint8_t* font) {
#ifdef RK86_LOADABLE
    if (!monitor) return nullptr;
    std::vector<uint8_t> rom(monitor, monitor + rom_words);
    if (!restored_monitor(rom)) return nullptr;
    if (font && sha1_hex(font, font_words) != rk86_font_sha1) return nullptr;
#else
    (void)monitor;
    (void)font;
#endif
    auto* e = new Engine;
    e->console = tier == 1;
    e->keep.assign(keep, keep + nkeep);
    e->watch.assign(watch, watch + nwatch);
#ifdef RK86_LOADABLE
    e->load_roms(rom, font);
#endif
    e->load(image);
    return e;
}

// The tier from the next clock on, which is recorded. 0, or -1 for a bad tier or role index, which
// changes nothing.
int rk86_set_tier(void* h, int tier, const int* keep, int nkeep) {
    if (tier < 0 || tier > 1 || nkeep < 0) return -1;
    for (int i = 0; i < nkeep; i++)
        if (keep[i] < 0 || keep[i] >= roles) return -1;
    auto* e = static_cast<Engine*>(h);
    if (e->console == (tier == 1)) return 0;
    e->console = tier == 1;
    e->keep.assign(keep, keep + nkeep);
    e->force = true;
    return 0;
}

// Whether the console tier passes over the quiet clocks, from the next run on. Off at create. The
// records, markers, stops and clock numbers are the same either way.
void rk86_set_skip(void* h, int on) { static_cast<Engine*>(h)->skip = on != 0; }

// the index of a copy of a 32 KiB image and its digest, for a Load
int rk86_stage(void* h, const uint8_t* image, const char* digest) {
    auto* e = static_cast<Engine*>(h);
    e->images.emplace_back(image, image + ram_words);
    e->digests.emplace_back(digest);
    return static_cast<int>(e->images.size()) - 1;
}

// 0 when queued, -1 for a kind this stub does not do or an image it does not have
int rk86_action(void* h, int64_t cycle, int kind, int64_t a, int64_t b) {
    if (kind < 0 || kind > 2) return -1;
    if (kind == 2 && (a < 0 || a >= static_cast<int64_t>(static_cast<Engine*>(h)->images.size()))) return -1;
    static_cast<Engine*>(h)->actions.push_back({cycle, kind, a, b});
    return 0;
}

// the length of the batch of up to [clocks] clocks, which rk86_batch holds until the next run
int64_t rk86_run(void* h, int64_t clocks, int stop) {
    return static_cast<Engine*>(h)->run(clocks, stop);
}

// the stops of the last run's mask that fired on its last clock
int rk86_stop_hits(void* h) { return static_cast<Engine*>(h)->hits; }

// 0, or -1 for an address out of range
int rk86_break(void* h, int addr, int on) {
    if (addr < 0 || addr > 0xffff) return -1;
    static_cast<Engine*>(h)->breaks[addr] = on != 0;
    return 0;
}

const uint8_t* rk86_batch(void* h) { return static_cast<Engine*>(h)->out.data(); }

int64_t rk86_cycle(void* h) { return static_cast<Engine*>(h)->cycle; }

#ifdef RK86_TEST
// Moves the counter forward without stepping the model; the next batch carries the jump in its first
// delta. -1 inside a RESET window, with actions queued or for a clock that has passed.
int rk86_test_set_cycle(void* h, int64_t cycle) {
    auto* e = static_cast<Engine*>(h);
    if (e->windowed || !e->actions.empty() || cycle < static_cast<int64_t>(e->cycle)) return -1;
    e->cycle = cycle;
    return 0;
}
#endif

int rk86_ram(void* h, unsigned address) {
    auto* e = static_cast<Engine*>(h);
    return address < ram_words ? e->top.rootp->RK86_JOIN(rk86_top__DOT__, RK86_RAM)[address] : -1;
}

// a byte of the monitor, or -1 past its 2 KiB. A loadable build reads the model's memory, and 10000-103FF
// are the bytes of its font: every other address answers as the constant build does.
#ifdef RK86_LOADABLE
int rk86_rom(void* h, unsigned address) {
    auto* e = static_cast<Engine*>(h);
    if (address < rom_words) return e->top.rootp->RK86_JOIN(rk86_top__DOT__, RK86_MONITOR)[address];
    if (address >= font_base && address < font_base + font_words)
        return e->top.rootp->RK86_JOIN(rk86_top__DOT__, RK86_FONT)[address - font_base];
    return -1;
}
#else
int rk86_rom(void*, unsigned address) { return address < rom_words ? rk86_rom_bytes[address] : -1; }
#endif

// 1 while the low window still maps the ROM, which RESET restores
int rk86_shadowed(void* h) { return static_cast<Engine*>(h)->top.obs_shadow; }

void rk86_close(void* h) {
    auto* e = static_cast<Engine*>(h);
    e->top.final();
    delete e;
}

}

#ifdef RK86_TRAIN
// the run that profiles the build: the boot in both tiers
int main() {
    std::vector<int> keep(roles);
    for (int i = 0; i < roles; i++) keep[i] = i;
    const std::vector<uint8_t> image(ram_words);
    for (int tier = 0; tier < 2; tier++) {
        void* h = rk86_create(tier, keep.data(), roles, nullptr, 0, image.data(), nullptr, nullptr);
        rk86_run(h, 6000000, 0);
        rk86_close(h);
    }
}
#endif
