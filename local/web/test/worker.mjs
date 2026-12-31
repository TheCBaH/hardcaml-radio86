// The worker of a build over the module, driven as the page drives it. It writes the session bundle
// the worker exports and the frames it posted, for a native replay to compare
// (rk86_cells_check). What it writes holds screens: a private directory.
// usage: node worker.mjs <rk86.mjs> <program> <scenario> <directory>
// A scenario named for a tape loads it, and waits for the screen of the directory's reference.txt, a
// line of Cells_log from a native run of that tape.
import assert from 'node:assert/strict';
import { readFileSync, writeFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

import { start } from '../app/worker_host.mjs';
import { rk86Engine } from '../wasm/rk86_engine.mjs';
import { keyLines } from './session.mjs';

const [modulePath, program, scenario, directory] = process.argv.slice(2);
const load = (path) => import(pathToFileURL(resolve(path)));

// the files of the site, from where the repository has them
const emulator = fileURLToPath(new URL('../../../thirdparty/emu80v4/dist/rk86/', import.meta.url));
const site = {
    'roms/sgr.bin': `${emulator}sgr.bin`,
    'tapes/TETRIS1.RK': `${emulator}sdcard/GAMES/TETRIS1.RK`,
    'tapes/XONIX.RK': `${emulator}sdcard/GAMES/XONIX.RK`,
};

const frames = [];
const notes = [];
const acks = new Map();
let glyphs;
const waiting = new Set();
const scope = {
    fetch: async (name) =>
        site[name] ? new Response(readFileSync(site[name])) : new Response(null, { status: 404 }),
    postMessage(m) {
        if (m.type === 'glyphs') glyphs = m;
        if (m.type === 'error') fail(`the worker says: ${m.text}`);
        if (m.type === 'frame') frames.push(m);
        if (m.type === 'note') notes.push(m.text);
        if (m.type === 'ack') acks.set(m.id, m.queued);
        for (const waiter of [...waiting]) waiter(m);
    },
};

function fail(why) {
    console.error(`worker test ${scenario}: ${why}`);
    process.exit(1);
}

// the next message that satisfies the predicate
const next = (what, predicate, seconds = 600) =>
    new Promise((done) => {
        const timer = setTimeout(() => fail(`no ${what} in ${seconds} s`), 1000 * seconds);
        const waiter = (m) => {
            if (!predicate(m)) return;
            waiting.delete(waiter);
            clearTimeout(timer);
            done(m);
        };
        waiting.add(waiter);
    });

const send = (message) => scope.onmessage({ data: message });
let id = 0;
const request = (type, fields = {}) => {
    send({ type, id: ++id, ...fields });
    return id;
};

// the codes of printable ASCII are their own; the rest are not looked for
const rows = (frame) =>
    Array.from({ length: frame.rows }, (_, row) =>
        String.fromCharCode(
            ...frame.codes.subarray(row * frame.columns, (row + 1) * frame.columns),
        ).replace(/[^\x20-\x5f]/g, ' '),
    );
const screen = (what, predicate) =>
    next(what, (m) => m.type === 'frame' && predicate(rows(m).map((r) => r.trim())));
const last = (lines) => lines.filter((l) => l !== '').at(-1) ?? '';
const prompt = (lines) => last(lines) === '-->';

const hex = (bytes) => Buffer.from(bytes).toString('hex');
// a frame as Cells_log writes one
const line = (f) =>
    [f.clock, f.rows, f.columns, f.cursor ? f.cursor.join(',') : '-', hex(f.codes), hex(f.attrs)]
        .join(' ');

// a key goes down or up, as a browser reports it
const move = (down) => (code, key, flags = {}) =>
    request('key', { down, code, key, shift: false, ctrl: false, ...flags });
const down = move(true);
const up = move(false);
function press(code, key, flags) {
    down(code, key, flags);
    up(code, key, flags);
}
// what was sent before has been delivered once a round has posted
const round = () => next('round', (m) => m.type === 'frame' || m.type === 'status');
// frames of emulated time, 20 ms each
function pass(count) {
    let n = 0;
    return next(`${count} frames`, (m) => m.type === 'frame' && ++n === count);
}

function ends(lines, ...tail) {
    const last = lines.slice(-tail.length);
    if (last.join() !== tail.join()) fail(`keys end ${last.join(', ')}, not ${tail.join(', ')}`);
}

const NONE = '0000000000000000 0';

// US Shift+2, which types @ there: the game keys hold both places, and the monitor taps its own @
// once. The policy changes in the round of the chord each way.
async function shift2() {
    const shift = ['ShiftLeft', 'Shift', { shift: true }];
    const two = ['Digit2', '@', { shift: true }];
    const typed = (c) => screen(c, (lines) => last(lines).includes(c));
    send({ type: 'policy', policy: 'game' });
    down(...shift);
    down(...two);
    await typed('"');
    up(...shift);
    await round();
    up(...two);
    await round();
    send({ type: 'policy', policy: 'monitor' });
    down(...shift);
    down(...two);
    up(...two);
    up(...shift);
    await typed('@');
    const lines = await exportSession();
    ends(
        lines,
        '0000000000040000 1',
        '0000000000040000 0',
        NONE,
        '0000000100000000 0',
        NONE,
    );
}

// A held through a policy change: the game has it again at its next repeat, and the monitor types
// nothing
async function repeated() {
    const a = ['KeyA', 'a'];
    for (const policy of ['game', 'monitor', 'game']) {
        send({ type: 'policy', policy });
        await round();
        down(...a);
        down(...a);
        await round();
    }
    up(...a);
    await round();
    send({ type: 'policy', policy: 'monitor' });
    const A = '0000000200000000 0';
    ends(await exportSession(), A, NONE, A, NONE);
}

// the messages of the debugger, and the next one of a kind
const tier = (name, state) =>
    next(`${state} on ${name}`, (m) => m.type === 'status' && m.tier === name && m.state === state);
async function memory(addr, len, view) {
    const reply = next('memory', (m) => m.type === 'mem_data');
    send({ type: 'mem', addr, len, view });
    const m = await reply;
    assert.equal(m.addr, addr);
    assert.equal(m.view, view);
    return { bytes: Array.from(m.bytes), tags: Array.from(m.tags) };
}
const debugState = (what) => next(what, (m) => m.type === 'debug_state');
// what the pane shows on entering the debugger: the registers, an instruction of the trail with its
// disassembly, and events, each labelled with its source (the bus has none for an instruction that only fetches)
function filled(m) {
    assert.ok(m.snapshot, 'the registers are known');
    assert.equal(m.report.kind, 'target', 'one instruction was stepped');
    assert.ok(m.trail.length >= 1, 'the trail has the instruction');
    const shape = /^[0-9A-F]{4} {2}[0-9a-f]{2}( [0-9a-f]{2})* {2}[^?\s]/;
    for (const l of m.trail) assert.match(l, shape, `a disassembled line: ${l}`);
    assert.ok(!m.trail.some((l) => l.endsWith('?')), 'no instruction shows ?');
    assert.ok(m.events.length > 0 && m.events.length <= 32, 'events are listed, at most 32');
    for (const l of m.events) assert.match(l, /^(CPU|bus|PPI|CRTC|DMA|act) +@\d+/, `a labelled event: ${l}`);
    assert.ok(m.events.some((l) => l.startsWith('CPU')), 'CPU events are listed');
}
const clean = (m, what) => assert.ok(m.tags.every((t) => t === 0), `${what}: every byte is there`);

// what the memory looks like at the prompt, after the fill of 0000-0003 with A5: the same
// before and after a tier swap
async function memoryViews(rom) {
    const where = (view, addr, len) => memory(addr, len, view);
    // the CPU reads the low window from the RAM now: A5 where the ROM has other bytes
    const low = await where('cpu', 0, 0x1000);
    clean(low, 'the low window');
    assert.deepEqual(low.bytes.slice(0, 4), [0xa5, 0xa5, 0xa5, 0xa5]);
    assert.notDeepEqual(low.bytes.slice(0, 0x800), rom.bytes, 'the low window is not the ROM');
    assert.deepEqual((await where('physical', 0, 0x1000)).bytes, low.bytes);
    // F000 mirrors F800, and so on up: the ROM every 2 KiB
    assert.deepEqual(await where('physical', 0xf800, 0x800), rom);
    assert.deepEqual(await where('cpu', 0xf000, 0x800), rom);
    assert.deepEqual(await where('cpu', 0xf800, 0x800), rom);
    // the edge of the RAM: a byte of it, then nothing mapped in the physical view and I/O in the CPU's
    const physical = await where('physical', 0x7fff, 2);
    assert.deepEqual(physical.tags, [0, 2]);
    assert.deepEqual(physical.bytes[1], 0);
    const cpu = await where('cpu', 0x7fff, 2);
    assert.deepEqual(cpu.tags, [0, 1]);
    assert.equal(cpu.bytes[0], physical.bytes[0]);
    const io = await where('cpu', 0x8000, 0x7000);
    assert.ok(io.tags.every((t) => t === 1) && io.bytes.every((b) => b === 0), 'I/O is not read');
    // the ROM's end and the top of the memory
    assert.deepEqual((await where('physical', 0xfffe, 2)).tags, [0, 0]);
    assert.deepEqual((await where('physical', 0x8000, 0x7800)).tags.slice(-1), [2]);
}

const scenarios = {
    // the pane's views and the keys through two tier switches
    async debug() {
        // before the first round: the ROM shadows the low window, so the CPU reads it there
        const rom = await memory(0xf800, 0x800, 'physical');
        clean(rom, 'the ROM');
        assert.equal(rom.bytes[0x90], 0xf0, 'F890');
        const shadowed = await memory(0, 0x800, 'cpu');
        assert.deepEqual(shadowed, rom, 'the shadowed low window is the ROM');
        await screen('prompt', prompt);

        // a switch cancelled as soon as it starts: the machine goes on in the Console tier
        const started = next('a switch', (m) => m.type === 'status' && m.state === 'switching');
        send({ type: 'debug', on: true });
        assert.equal((await started).progress, 0);
        const cancelled = tier('console', 'running');
        send({ type: 'debug', on: false });
        await cancelled;
        await pass(3);
        for (const [code, key] of [
            ['KeyF', 'f'],
            ['Digit0', '0'],
            ['Comma', ','],
            ['Digit3', '3'],
            ['Comma', ','],
            ['KeyA', 'a'],
            ['Digit5', '5'],
            ['Enter', 'Enter'],
        ]) {
            press(code, key);
        }
        await screen('the fill', (lines) => lines.some((l) => l.includes('F0,3,A5')) && prompt(lines));
        const before = await memory(0, 4, 'cpu');
        assert.deepEqual(before.bytes, [0xa5, 0xa5, 0xa5, 0xa5]);
        await memoryViews(rom);

        // the switch to Full: keys and a policy change that arrive in it are queued, and delivered at
        // the clock it keeps
        const full = tier('full', 'paused');
        const state = debugState('the state after the switch');
        send({ type: 'debug', on: true });
        send({ type: 'policy', policy: 'game' });
        const shift = ['ShiftLeft', 'Shift', { shift: true }];
        const two = ['Digit2', '@', { shift: true }];
        const queued = [down(...shift), down(...two)];
        for (const n of queued) assert.equal(acks.get(n), true, `key ${n} is queued`);
        await full;
        const landed = await state;
        const clock = landed.clock;
        filled(landed);
        await memoryViews(rom);
        // the reads leave the clock where it was
        const again = debugState('the state again');
        send({ type: 'debug', on: true });
        assert.equal((await again).clock, clock, 'the memory reads did not run the machine');

        // the chord holds both keys in the game policy until they are released
        const typed = (c) => screen(c, (lines) => last(lines).includes(c));
        const shown = typed('"');
        send({ type: 'run' });
        await shown;
        up(...shift);
        await round();
        up(...two);
        await round();
        const held = tier('full', 'paused');
        send({ type: 'pause' });
        await held;

        // and back: the monitor's @ is tapped once, with the keys pressed while it switches
        const live = tier('console', 'running');
        send({ type: 'debug', on: false });
        send({ type: 'policy', policy: 'monitor' });
        const chord = [down(...shift), down(...two), up(...two), up(...shift)];
        for (const n of chord) assert.equal(acks.get(n), true, `key ${n} is queued`);
        await live;
        await typed('@');
        await pass(5);
        ends(
            await exportSession(),
            '0000000000040000 1',
            '0000000000040000 0',
            NONE,
            '0000000100000000 0',
            NONE,
        );
        await memoryViews(rom);
    },

    // boot to the monitor's prompt, then type a dump command and see its last line
    async boot() {
        await screen('prompt', prompt);
        press('KeyD', 'd');
        press('Digit0', '0');
        press('Comma', ',');
        press('Digit3', '3');
        press('KeyF', 'f');
        press('KeyF', 'f');
        press('Enter', 'Enter');
        await screen('dump', (lines) => lines.some((l) => l.startsWith('03F0')) && prompt(lines));
        await shift2();
        await repeated();
    },
    async XONIX() {
        await game('XONIX');
        await play();
    },
};

// an export with a key held, then keys while another tape loads: it still starts, and none stays down
async function play() {
    const started = 'the program started: game keys';
    if (!notes.some((n) => n.endsWith(started))) {
        await next(started, (m) => m.type === 'note' && m.text.endsWith(started));
    }
    down('ArrowRight', 'ArrowRight');
    await round();
    ends(await exportSession('-held'), '0000000000004000 0');
    up('ArrowRight', 'ArrowRight');
    await pass(10);
    request('load', { tape: 'TETRIS1' });
    await next('load', (m) => m.type === 'note' && m.text === 'loading TETRIS1');
    down('ArrowLeft', 'ArrowLeft');
    press('KeyA', 'a');
    await screen('the other game', (lines) => lines.some((l) => l.includes('<<<')));
    up('ArrowLeft', 'ArrowLeft');
    await pass(10);
    ends(await exportSession(), NONE);
}

// the codes and attributes of a line of Cells_log, but for the underline, which the cursor blinks
const shown = (codes, attrs) => `${codes} ${hex(Buffer.from(attrs, 'hex').map((a) => a & ~4))}`;

// a tape from the menu reaches the screen of the native run
async function game(name) {
    const [, , , , codes, attrs] = readFileSync(join(directory, 'reference.txt'), 'utf8')
        .trim()
        .split(' ');
    const reference = shown(codes, attrs);
    await screen('prompt', prompt);
    request('load', { tape: name });
    await next(
        'screen of the game',
        (m) => m.type === 'frame' && shown(hex(m.codes), hex(m.attrs)) === reference,
    );
}

// writes session<suffix>.tar and the frames it covers, and gives its key lines
async function exportSession(suffix = '') {
    const bundle = next('bundle', (m) => m.type === 'bundle');
    request('export');
    const { name, bytes } = await bundle;
    if (!/^rk86-session-\d+\.tar$/.test(name)) fail(`a bundle named ${name}`);
    writeFileSync(join(directory, `session${suffix}.tar`), bytes);
    const covered = frames.map((f) => `${line(f)}\n`).join('');
    writeFileSync(join(directory, `frames${suffix}.txt`), covered);
    return keyLines(bytes);
}

const { default: createRk86 } = await load(modulePath);
await start(scope, { createRk86, rk86Engine, program: () => load(program), build: 'test' });
const ready = next('ready', (m) => m.type === 'ready', 60);
send({ type: 'hello', version: 'rk86-web/1' });
const { backend } = await ready;
send({ type: 'speed', speed: 'max' });
await (scenarios[scenario] ?? (() => game(scenario)))();
if (glyphs?.rows?.length !== 128 * glyphs?.lines) fail('no font glyphs');
await exportSession();
console.log(`worker test ${scenario}: ${backend}: ${frames.length} frames, ${notes.length} notes`);
process.exit(0);
