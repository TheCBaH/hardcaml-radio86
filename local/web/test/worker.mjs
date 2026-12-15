// The worker of a build over the module, driven as the page drives it. It writes the session bundle
// the worker exports and the frames it posted, for a native replay to compare
// (rk86_cells_check). What it writes holds screens: a private directory.
// usage: node worker.mjs <rk86.mjs> <program> <scenario> <directory>
// A scenario named for a tape loads it, and waits for the screen of the directory's reference.txt, a
// line of Cells_log from a native run of that tape.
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
let glyphs;
let listener = () => {};
const scope = {
    fetch: async (name) =>
        site[name] ? new Response(readFileSync(site[name])) : new Response(null, { status: 404 }),
    postMessage(m) {
        if (m.type === 'glyphs') glyphs = m;
        if (m.type === 'error') fail(`the worker says: ${m.text}`);
        if (m.type === 'frame') frames.push(m);
        if (m.type === 'note') notes.push(m.text);
        listener(m);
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
        listener = (m) => {
            if (!predicate(m)) return;
            listener = () => {};
            clearTimeout(timer);
            done(m);
        };
    });

const send = (message) => scope.onmessage({ data: message });
let id = 0;
const request = (type, fields = {}) => send({ type, id: ++id, ...fields });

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

const scenarios = {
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
