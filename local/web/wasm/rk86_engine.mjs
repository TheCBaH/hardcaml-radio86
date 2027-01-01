// The engine's C ABI (local/verilog/rk86_samples_stub.cpp) over the module web-wasm.sh builds, for
// the adapters. Images, digests and batches are strings of one byte a character, which both
// js_of_ocaml and Melange take as OCaml strings; clocks are numbers, which cross as BigInt.
export function rk86Engine(M) {
    // the stub reads that much of an image
    const ramWords = 0x8000;

    const toBigInt = (clocks) => {
        if (!Number.isSafeInteger(clocks) || clocks < 0) throw new RangeError(`rk86: clock ${clocks}`);
        return BigInt(clocks);
    };
    const toNumber = (clocks) => {
        const n = Number(clocks);
        if (!Number.isSafeInteger(n)) throw new RangeError(`rk86: clock ${clocks}`);
        return n;
    };
    // a mask from the two halves of 32 bits that an int of JavaScript holds
    const mask = (low, high) => (BigInt(high >>> 0) << 32n) | BigInt(low >>> 0);

    // M.HEAPU8 is replaced when the memory grows: it is read from the module at each use
    const withMemory = (sizes, f) => {
        const pointers = [];
        try {
            for (const size of sizes) pointers.push(M._malloc(size || 1));
            if (pointers.includes(0)) throw new Error('rk86: out of memory');
            return f(...pointers);
        } finally {
            pointers.forEach((p) => M._free(p));
        }
    };
    const putString = (p, s) => {
        const heap = M.HEAPU8;
        for (let i = 0; i < s.length; i++) heap[p + i] = s.charCodeAt(i);
    };
    const putCString = (p, s) => {
        putString(p, s);
        M.HEAPU8[p + s.length] = 0;
    };
    const getString = (p, length) => {
        const bytes = M.HEAPU8.subarray(p, p + length);
        let s = '';
        for (let i = 0; i < length; i += 0x8000)
            s += String.fromCharCode.apply(null, bytes.subarray(i, i + 0x8000));
        return s;
    };
    const image = (s) => {
        if (s.length !== ramWords) throw new RangeError(`rk86: an image of ${s.length} bytes`);
        return s;
    };

    return {
        roles() {
            const p = M._rk86_roles();
            return getString(p, M.HEAPU8.indexOf(0, p) - p);
        },
        // tier: 0 full, 1 console; keep: the Full index of each role the tier sends
        create(tier, keep, watch, bytes) {
            image(bytes);
            return withMemory([4 * keep.length, 2 * watch.length, ramWords], (k, w, i) => {
                const heap = new DataView(M.HEAPU8.buffer);
                keep.forEach((role, n) => heap.setInt32(k + 4 * n, role, true));
                watch.forEach((address, n) => heap.setUint16(w + 2 * n, address, true));
                putString(i, bytes);
                const h = M._rk86_create(tier, k, keep.length, w, watch.length, i);
                M._rk86_set_skip(h, 1);
                return h;
            });
        },
        // -1 for a bad tier or role
        setTier(h, tier, keep) {
            return withMemory([4 * keep.length], (k) => {
                const heap = new DataView(M.HEAPU8.buffer);
                keep.forEach((role, n) => heap.setInt32(k + 4 * n, role, true));
                return M._rk86_set_tier(h, tier, k, keep.length);
            });
        },
        stage(h, bytes, digest) {
            image(bytes);
            return withMemory([ramWords, digest.length + 1], (i, d) => {
                putString(i, bytes);
                putCString(d, digest);
                return M._rk86_stage(h, i, d);
            });
        },
        keys(h, cycle, low, high, modifiers) {
            return M._rk86_action(h, toBigInt(cycle), 0, mask(low, high), BigInt(modifiers));
        },
        reset(h, cycle) {
            return M._rk86_action(h, toBigInt(cycle), 1, 0n, 0n);
        },
        load(h, cycle, index) {
            return M._rk86_action(h, toBigInt(cycle), 2, BigInt(index), 0n);
        },
        // the batch, a copy
        run(h, clocks, stop) {
            const length = Number(M._rk86_run(h, toBigInt(clocks), stop));
            return getString(M._rk86_batch(h), length);
        },
        // the stops of the last run's mask that fired on its last clock
        hits(h) {
            return M._rk86_stop_hits(h);
        },
        setBreak(h, address, on) {
            return M._rk86_break(h, address, on);
        },
        // of a test build
        seed(h, cycle) {
            if (!M._rk86_test_set_cycle) throw new Error('rk86: not a test build');
            return M._rk86_test_set_cycle(h, toBigInt(cycle));
        },
        cycle(h) {
            return toNumber(M._rk86_cycle(h));
        },
        ram(h, address) {
            return M._rk86_ram(h, address);
        },
        // a byte of the monitor, or -1 past its 2 KiB
        rom(h, address) {
            return M._rk86_rom(h, address);
        },
        // 1 while the low window maps the ROM
        shadowed(h) {
            return M._rk86_shadowed(h);
        },
        close(h) {
            M._rk86_close(h);
        },
    };
}
