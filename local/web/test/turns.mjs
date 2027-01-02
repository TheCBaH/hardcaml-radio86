// The worker of a build over the module on a workload of play.mjs, whose keys and ends follow the machine's
// clock: Node starves timers while the worker runs.
// usage: node turns.mjs [--no-start] [--live true|false] [--expect general|live]
//     <rk86.mjs> <program> <workload> <mode> <output>
//   time: how long the machine takes at full speed, as JSON; figures only. The workload may also be
//     debugger: the run of debugger.mjs.
//   frames: every frame and note the worker posts, a line each, at 100%, for a byte comparison of two builds.
//     The worker's clock is the machine's, so the rounds do not depend on the host. Holds screens: a
//     private file.
//   --no-start leaves a game at its title, which must be refused.
//   --live is that of Worker.create, whose default holds without it; --expect is the path that its console
//     rounds must take.
// Exits with 3 when the rounds took the other path, and with 4 when the guest is not in play (play.mjs) before the measured interval or at its end.
import { readFileSync, writeFileSync } from 'node:fs';
import { resolve } from 'node:path';
import { parseArgs } from 'node:util';
import { fileURLToPath, pathToFileURL } from 'node:url';

import { start } from '../app/worker_host.mjs';
import { rk86Engine } from '../wasm/rk86_engine.mjs';
import { budget, debuggerRun } from './debugger.mjs';
import { PathError, checkPath, wrongPath } from './path.mjs';
import { inPlay, schedule } from './play.mjs';
import { line } from './session.mjs';

const { values: options, positionals } = parseArgs({
    options: {
        'no-start': { type: 'boolean', default: false },
        live: { type: 'string' },
        expect: { type: 'string' },
    },
    allowPositionals: true,
});
const [modulePath, program, workload, mode, output] = positionals;
if (!output || !['time', 'frames'].includes(mode) || ![undefined, 'true', 'false'].includes(options.live)) {
    throw new Error('usage: see turns.mjs');
}
const load = (path) => import(pathToFileURL(resolve(path)));
const emulator = fileURLToPath(new URL('../../../thirdparty/emu80v4/dist/rk86/', import.meta.url));
const site = {
    'roms/sgr.bin': `${emulator}sgr.bin`,
    'tapes/TETRIS1.RK': `${emulator}sdcard/GAMES/TETRIS1.RK`,
    'tapes/XONIX.RK': `${emulator}sdcard/GAMES/XONIX.RK`,
};
// the debugger starts from the prompt
const debugging = workload === 'debugger' && mode === 'time';
const guest = debugging ? 'boot' : workload;
const { actions, from, until } = schedule(guest, { start: !options['no-start'] });

function fail(why, status = 1) {
    console.error(`turns ${workload}: ${why}`);
    process.exit(status);
}

const rounds = { general: 0, live: 0 };
function end() {
    try {
        checkPath(options.expect, rounds);
    } catch (e) {
        fail(e.message, e instanceof PathError ? wrongPath : 1);
    }
    process.exit(0);
}

let clock = 0;
let engineMs = 0;
let frames = 0;
let last = null;
const posted = [];
const scope = {
    fetch: async (name) => new Response(readFileSync(site[name])),
    postMessage(m) {
        if (m.type === 'error') fail(`the worker says: ${m.text}`);
        if (m.type === 'frame') {
            frames++;
            last = m;
        }
        if (debugging) run.see(m);
        if (mode !== 'frames') return;
        if (m.type === 'frame') posted.push(`frame ${line(m)}\n`);
        if (m.type === 'note') posted.push(`note ${m.text}\n`);
    },
};
let id = 0;
const send = (message) => scope.onmessage({ data: { id: ++id, ...message } });

const run = debuggerRun(send, (ms, why) => {
    if (ms === null) fail(why);
    const rate = Math.round((1000 * budget) / ms);
    writeFileSync(output, `${JSON.stringify({ workload, rate })}\n`);
    console.log(`turns ${workload}: ${(rate / 1e6).toFixed(2)} M clocks a second`);
    end();
});

function engine(M) {
    const e = rk86Engine(M);
    const engineRun = e.run;
    e.run = (h, ...rest) => {
        const began = performance.now();
        const batch = engineRun(h, ...rest);
        engineMs += performance.now() - began;
        clock = e.cycle(h);
        return batch;
    };
    return e;
}

const mark = () => ({ ms: performance.now(), clock, engineMs });
const checked = (when) => (last && inPlay[guest](last)) || fail(`not in play ${when}`, 4);
const plain = [];
const field = [];

function finish(a, b) {
    if (mode === 'frames') {
        writeFileSync(output, posted.join(''));
        console.log(`turns ${workload}: ${frames} frames, ${posted.length - frames} notes`);
        end();
    }
    const seconds = (b.clock - a.clock) / 16e6;
    const per = (ms) => Number((ms / 1000 / seconds).toFixed(3));
    const quantiles = (l) => {
        l.sort((x, y) => x - y);
        const at = (p) => (l.length ? Number(l[Math.floor(p * (l.length - 1))].toFixed(2)) : null);
        return { n: l.length, p50: at(0.5), p95: at(0.95) };
    };
    // seconds of the host for one of the machine, and the turns in milliseconds
    const figures = {
        workload,
        rate: Math.round((1000 * (b.clock - a.clock)) / (b.ms - a.ms)),
        all: per(b.ms - a.ms),
        engine: per(b.engineMs - a.engineMs),
        plain: quantiles(plain),
        field: quantiles(field),
    };
    writeFileSync(output, `${JSON.stringify(figures)}\n`);
    console.log(
        `turns ${workload}: ${figures.all} s for a second, ${figures.engine} of them the engine; ` +
            `a turn p50/p95 ${figures.plain.p50}/${figures.plain.p95} ms, ` +
            `with a field end ${figures.field.p50}/${figures.field.p95} ms`,
    );
    end();
}

// the actions that are due, and the turn
let begun = null;
function turn(work) {
    while (actions.length && clock >= actions[0].clock) send(actions.shift().message);
    if (!begun && clock >= from) {
        checked('at the start');
        begun = mark();
        if (debugging) run.enter();
    } else if (begun && !debugging && clock >= until) {
        const end = mark();
        checked('at the end');
        finish(begun, end);
    }
    const before = frames;
    const began = performance.now();
    work();
    if (begun) (frames > before ? field : plain).push(performance.now() - began);
}

const { default: createRk86 } = await load(modulePath);
await start(scope, {
    createRk86,
    rk86Engine: engine,
    build: 'test',
    live: options.live && options.live === 'true',
    onRound: (live) => rounds[live ? 'live' : 'general']++,
    program() {
        const host = globalThis.rk86Host;
        const { defer } = host;
        host.defer = (ms, f) => defer(mode === 'frames' ? 0 : ms, () => turn(f));
        if (mode === 'frames') host.now = () => clock / 16000;
        return load(program);
    },
});
send({ type: 'hello', version: 'rk86-web/2' });
if (mode === 'time') send({ type: 'speed', speed: 'max' });
