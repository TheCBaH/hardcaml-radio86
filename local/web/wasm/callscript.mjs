// The Node driver of the call scripts (local/rk86/engine/callscript), over the WebAssembly build of
// the engine. It prints what rk86_callscript replay prints for the native build.
// usage: node callscript.mjs [--time] [--skip] [--dump <line> <directory>] [--corrupt-read|rom|shadow|hits] <rk86.mjs> <script>
import { createHash } from 'node:crypto';
import { readFileSync, writeFileSync } from 'node:fs';
import { dirname, join, resolve } from 'node:path';
import { pathToFileURL } from 'node:url';

const ramWords = 0x8000;
const args = process.argv.slice(2);
let time = false;
let skip = false;
let dump = null;
let corruptRead = false;
let corruptHits = false;
let corruptRom = false;
let corruptShadow = false;
while (args[0]?.startsWith('--')) {
    const flag = args.shift();
    if (flag === '--time') time = true;
    else if (flag === '--skip') skip = true;
    else if (flag === '--dump') dump = { line: Number(args.shift()), dir: args.shift() };
    else if (flag === '--corrupt-read') corruptRead = true;
    else if (flag === '--corrupt-hits') corruptHits = true;
    else if (flag === '--corrupt-rom') corruptRom = true;
    else if (flag === '--corrupt-shadow') corruptShadow = true;
    else throw new Error(`unknown flag ${flag}`);
}
const [modulePath, scriptPath] = args;
const createRk86 = (await import(pathToFileURL(resolve(modulePath)))).default;
const M = await createRk86();

// HEAPU8 is replaced when the memory grows: it is read from the module at each use
const alloc = (bytes) => {
    const p = M._malloc(bytes.length || 1);
    M.HEAPU8.set(bytes, p);
    return p;
};
const withMemory = (buffers, f) => {
    const pointers = buffers.map(alloc);
    try {
        return f(...pointers);
    } finally {
        pointers.forEach((p) => M._free(p));
    }
};
const cString = (s) => Buffer.from(`${s}\0`, 'latin1');
const readCString = (p) => {
    let end = p;
    while (M.HEAPU8[end] !== 0) end++;
    return Buffer.from(M.HEAPU8.slice(p, end)).toString('latin1');
};
const words = (Type, list) => new Uint8Array(Type.from(list).buffer);
const sha256 = (bytes) => createHash('sha256').update(bytes).digest('hex');

const varint = (out, n) => {
    for (; n >= 0x80; n = Math.floor(n / 0x80)) out.push((n % 0x80) | 0x80);
    out.push(n);
};
// the header of rk86-samples/2, from the roles the module names
function header(tier, keep, watch) {
    const roles = readCString(M._rk86_roles()).split(',').map((r) => r.split(':'));
    const out = [...Buffer.from('rk86-samples/2\n'), tier === 'full' ? 0 : 1];
    varint(out, keep.length);
    for (const i of keep) {
        const [name, width] = roles[i];
        varint(out, name.length);
        out.push(...Buffer.from(name));
        varint(out, Number(width));
    }
    varint(out, watch.length);
    for (const a of watch) out.push(a & 0xff, a >> 8);
    return Uint8Array.from(out);
}

const list = (word) => {
    const values = word.slice(word.indexOf('=') + 1);
    return values === '' ? [] : values.split(',').map(Number);
};
const image = (file) => {
    const out = new Uint8Array(ramWords);
    if (file !== 'zero') out.set(readFileSync(join(dirname(scriptPath), file)));
    return out;
};

let engine = 0;
let runClocks = 0;
let runNs = 0n;
const corrupted = {};
let corruptedHits = false;
let corruptedShadow = false;
const live = () => {
    if (!engine) throw new Error('there is no engine');
    return engine;
};

// the bytes from addr up to len or the first the engine refuses; a corrupted run has its first byte wrong
const read = (name, get, addr, len, corrupt) => {
    const out = [];
    for (let i = 0; i < Number(len); i++) {
        const v = get(Number(addr) + i);
        if (v < 0) break;
        out.push(v);
    }
    const bytes = Uint8Array.from(out);
    if (corrupt && !corrupted[name] && bytes.length > 0) {
        bytes[0] ^= 1;
        corrupted[name] = true;
    }
    return [`${name} ${bytes.length} ${sha256(bytes)}`, bytes];
};

const operations = {
    create(tier, keepWord, watchWord, imageWord) {
        const keep = list(keepWord);
        const watch = list(watchWord);
        engine = withMemory(
            [words(Int32Array, keep), words(Uint16Array, watch), image(imageWord.slice(6))],
            (k, w, i) => M._rk86_create(tier === 'full' ? 0 : 1, k, keep.length, w, watch.length, i),
        );
        M._rk86_set_skip(engine, skip ? 1 : 0);
        const bytes = header(tier, keep, watch);
        return [`create ${sha256(bytes)} ${readCString(M._rk86_roles())}`, bytes];
    },
    tier(tier, keepWord) {
        const h = live();
        const keep = list(keepWord);
        const rc = withMemory([words(Int32Array, keep)], (k) =>
            M._rk86_set_tier(h, tier === 'full' ? 0 : 1, k, keep.length),
        );
        return [`tier ${rc}`];
    },
    stage(digest, file) {
        const h = live();
        const index = withMemory([image(file), cString(digest)], (i, d) => M._rk86_stage(h, i, d));
        return [`stage ${index}`];
    },
    action(cycle, kind, a, b) {
        const rc = M._rk86_action(live(), BigInt(cycle), Number(kind), BigInt(a), BigInt(b));
        return [`action ${rc}`];
    },
    run(clocks, stop) {
        const h = live();
        const from = M._rk86_cycle(h);
        const start = process.hrtime.bigint();
        const length = Number(M._rk86_run(h, BigInt(clocks), Number(stop)));
        runNs += process.hrtime.bigint() - start;
        const cycle = M._rk86_cycle(h);
        runClocks += Number(cycle - from);
        const p = M._rk86_batch(h);
        const bytes = M.HEAPU8.slice(p, p + length);
        let hits = M._rk86_stop_hits(h);
        if (corruptHits && !corruptedHits) {
            hits ^= 1;
            corruptedHits = true;
        }
        return [`run ${length} ${sha256(bytes)} ${cycle} ${hits}`, bytes];
    },
    break(addr, on) {
        return [`break ${M._rk86_break(live(), Number(addr), Number(on))}`];
    },
    ram(addr, len) {
        return read('ram', (a) => M._rk86_ram(live(), a), addr, len, corruptRead);
    },
    rom(addr, len) {
        return read('rom', (a) => M._rk86_rom(live(), a), addr, len, corruptRom);
    },
    shadowed() {
        let flag = M._rk86_shadowed(live());
        if (corruptShadow && !corruptedShadow) {
            flag ^= 1;
            corruptedShadow = true;
        }
        return [`shadowed ${flag}`];
    },
    seed(cycle) {
        const h = live();
        M._rk86_test_set_cycle(h, BigInt(cycle));
        return [`seed ${M._rk86_cycle(h)}`];
    },
    close() {
        M._rk86_close(live());
        engine = 0;
        return ['close'];
    },
};

const lines = readFileSync(scriptPath, 'utf8').split('\n');
if (lines.at(-1) === '') lines.pop();
lines.forEach((line, i) => {
    const [op, ...rest] = line.split(' ');
    if (!Object.hasOwn(operations, op)) throw new Error(`line ${i + 1}: unknown operation`);
    const [result, bytes = new Uint8Array()] = operations[op](...rest);
    process.stdout.write(`${result}\n`);
    if (dump?.line === i + 1) writeFileSync(join(dump.dir, `wasm-${dump.line}.bin`), bytes);
});
if (time) {
    const seconds = Number(runNs) / 1e9;
    console.error(
        `wasm: ${runClocks} clocks in ${seconds.toFixed(2)} s, ${Math.round(runClocks / seconds)} clocks/s`,
    );
}
