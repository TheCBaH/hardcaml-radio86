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

// a key goes down and up, as a browser reports it
function press(code, key, flags = {}) {
    const event = { code, key, shift: false, ctrl: false, ...flags };
    request('key', { down: true, ...event });
    request('key', { down: false, ...event });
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
    },
};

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

async function exportSession() {
    const bundle = next('bundle', (m) => m.type === 'bundle');
    request('export');
    const { name, bytes } = await bundle;
    if (!/^rk86-session-\d+\.tar$/.test(name)) fail(`a bundle named ${name}`);
    writeFileSync(join(directory, 'session.tar'), bytes);
    writeFileSync(join(directory, 'frames.txt'), frames.map((f) => `${line(f)}\n`).join(''));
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
