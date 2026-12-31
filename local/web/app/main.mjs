// The page: the worker's frames on the canvas and its status, and the keyboard and controls as
// messages to it (rk86-web/1).
import { download } from './download.mjs';
import { keyUse } from './keys.mjs';
import {
    address,
    memoryRows,
    parseAddress,
    registers,
    reportText,
    stateText,
    HINTS,
    debugButton,
    listText,
} from './pane.mjs';
import { Screen } from './renderer.mjs';

const element = (id) => document.getElementById(id);
const canvas = element('screen');
let screen = new Screen(canvas);
const focusScreen = () => canvas.focus({ preventScroll: true });
// the worker is replaced after a failure; it is ready once it has said so
let worker;
let ready = false;
let failed = false;
let cause = null;

let id = 0;
const send = (type, fields = {}) => worker.postMessage({ type, ...fields });
const request = (type, fields = {}) => send(type, { id: ++id, ...fields });

function note(text, error = false) {
    element('note').textContent = text;
    element('note').className = error ? 'error' : '';
}

// only the newest frame is drawn, once a repaint
let pending = null;
function draw(frame) {
    if (!pending) {
        requestAnimationFrame(() => {
            if (pending) screen.frame(pending);
            pending = null;
        });
    }
    pending = frame;
}

// the debugger pane: it follows the worker's tier, and asks for its views
const pane = {
    tier: 'console',
    state: 'running',
    view: null, // the memory read that is on show
    breaks: new Set(),
};
// the page shows no state before the first of the worker's
const empty = { snapshot: null, trail: [], events: [], report: null };
const commands = ['run', 'pause', 'step-tstate', 'step-instr', 'step-frame'];

function paneButtons() {
    const full = pane.tier === 'full' && pane.state !== 'switching' && !failed;
    for (const name of commands) element(name).disabled = !full;
    element('run').disabled = !full || pane.state === 'running';
    element('pause').disabled = !full || pane.state === 'paused';
    element('mem-read').disabled = !full;
    const { label, open } = debugButton(pane);
    element('debug').textContent = label;
    element('debug').setAttribute('aria-expanded', String(open));
    element('pane').hidden = !open;
}

function readMemory() {
    const addr = parseAddress(element('mem-addr').value);
    const len = Number(element('mem-len').value);
    if (addr === null || !Number.isInteger(len) || len < 1 || len > 256 || addr + len > 0x10000) {
        note('memory: an address of 0 to FFFF and 1 to 256 bytes within it', true);
        return;
    }
    send('mem', { addr, len, view: element('mem-view').value });
}

function showBreaks() {
    const list = element('breaks');
    list.replaceChildren();
    for (const addr of [...pane.breaks].sort((a, b) => a - b)) {
        const remove = document.createElement('button');
        remove.type = 'button';
        remove.textContent = `${address(addr)} \u00d7`;
        remove.dataset.break = address(addr);
        remove.addEventListener('click', () => {
            pane.breaks.delete(addr);
            send('break', { addr, on: false });
            showBreaks();
        });
        list.append(remove);
    }
}

function showState(m) {
    const rows = registers(m.snapshot);
    const table = element('regs');
    table.replaceChildren();
    if (rows.length === 0) {
        const cell = table.insertRow().insertCell();
        cell.className = 'hint';
        cell.textContent = HINTS.registers;
    }
    for (const [name, text] of rows) {
        const row = table.insertRow();
        const head = document.createElement('th');
        head.textContent = name;
        row.append(head);
        row.insertCell().textContent = text;
    }
    element('trail').textContent = listText(m.trail, HINTS.trail);
    element('events').textContent = listText(m.events, HINTS.events);
    element('report').textContent = reportText(m.report);
    if (pane.view) readMemory();
}

// the pane as it is when the debugger opens: nothing shown, and no memory read to follow
function clearPane() {
    pane.view = null;
    element('mem').replaceChildren();
    showState(empty);
}

function showMemory(m) {
    pane.view = m.view;
    const out = element('mem');
    out.replaceChildren();
    for (const [first, cells] of memoryRows(m)) {
        const row = document.createElement('div');
        row.className = 'row';
        const label = document.createElement('span');
        label.className = 'address';
        label.textContent = address(first);
        row.append(label);
        for (const [addr, text] of cells) {
            const cell = document.createElement('span');
            cell.dataset.addr = address(addr);
            cell.textContent = text;
            row.append(' ', cell);
        }
        out.append(row);
    }
}

// what says that the machine is gone, until Reset starts another
function fail() {
    failed = true;
    note(`${cause ?? 'the machine stopped'}: Reset starts it again`, true);
    paneButtons();
}

const receive = {
    ready(m) {
        ready = true;
        note(`${m.backend} ${m.build}`);
    },
    glyphs: (m) => screen.glyphs(m),
    frame: draw,
    status(m) {
        const seconds = (Number(m.cycle) / 16e6).toFixed(1);
        element('status').textContent =
            `${seconds} s  ${Math.round(100 * m.rate)}%  ${stateText(m)}  tier: ${m.tier}  keys: ${m.policy}`;
        if (document.activeElement !== element('policy')) element('policy').value = m.policy;
        if (m.tier === 'console' && pane.tier === 'full') clearPane();
        pane.tier = m.tier;
        pane.state = m.state;
        element('pane-state').textContent = stateText(m);
        paneButtons();
        if (m.state === 'failed') fail();
    },
    debug_state: showState,
    mem_data: showMemory,
    bundle(m) {
        download(m, document);
        note(`saved ${m.name}`);
    },
    note: (m) => note(m.text),
    error(m) {
        cause = m.text;
        note(m.text, true);
        if (!ready) fail();
    },
};

function start() {
    const started = new Worker(new URL('./worker.mjs', import.meta.url), { type: 'module' });
    worker = started;
    ready = failed = false;
    cause = null;
    // what a replaced worker still says is not heard
    started.onmessage = (e) => started === worker && receive[e.data.type]?.(e.data);
    started.onerror = (e) => {
        if (started !== worker) return;
        cause = e.message || 'the worker failed';
        fail();
    };
    send('hello', { version: 'rk86-web/1' });
}

// a new worker, and the page as it was at the start but for the speed
function restart() {
    worker.terminate();
    pending = null;
    screen = new Screen(canvas);
    canvas.getContext('2d').clearRect(0, 0, canvas.width, canvas.height);
    Object.assign(pane, { tier: 'console', state: 'running' });
    pane.breaks.clear();
    showBreaks();
    clearPane();
    element('pane-state').textContent = '';
    element('status').textContent = 'starting';
    element('policy').value = 'monitor';
    note('');
    start();
    send('speed', { speed: element('speed').value });
    paneButtons();
}
start();

const use = (e) => keyUse(e, { body: document.body, screen: canvas });

function key(down, e) {
    if (failed) return;
    request('key', {
        down,
        code: e.code,
        key: e.key,
        shift: e.shiftKey,
        ctrl: e.ctrlKey,
    });
}

addEventListener('keydown', (e) => {
    const whose = use(e);
    if (whose === 'browser') return;
    e.preventDefault();
    if (whose === 'leave') element('tape').focus();
    else key(true, e);
});
// every release is passed on, so that no key stays down; a control's is left to work it
addEventListener('keyup', (e) => {
    if (use(e) === 'machine') e.preventDefault();
    key(false, e);
});
const blur = () => failed || request('blur');
addEventListener('blur', blur);
document.addEventListener('visibilitychange', () => {
    if (document.hidden) blur();
});

// a control gives the keyboard back to the machine
element('tape').addEventListener('change', (e) => {
    if (e.target.value) request('load', { tape: e.target.value });
    e.target.value = '';
    focusScreen();
});
element('reset').addEventListener('click', () => {
    if (failed) restart();
    else request('reset');
    focusScreen();
});
element('export').addEventListener('click', () => {
    request('export');
    focusScreen();
});
element('close').addEventListener('click', () => {
    send('debug', { on: false });
    focusScreen();
});
element('debug').addEventListener('click', () => {
    // the status names the tier the machine is in: a switch goes to the other, and cancelling asks for this
    const full = pane.tier === 'full';
    send('debug', { on: pane.state === 'switching' ? full : !full });
    focusScreen();
});
const budget = () => {
    const text = element('budget').value.trim();
    return text === '' ? null : Number(text);
};
const command = (type, fields = {}) => () => {
    send(type, { ...fields, budget: budget() });
    focusScreen();
};
element('run').addEventListener('click', command('run'));
element('pause').addEventListener('click', () => {
    send('pause');
    focusScreen();
});
for (const kind of ['tstate', 'instr', 'frame']) {
    element(`step-${kind}`).addEventListener('click', command('step', { kind }));
}
element('break-add').addEventListener('click', () => {
    const addr = parseAddress(element('break-addr').value);
    if (addr === null) return note('breakpoint: an address of 0 to FFFF', true);
    pane.breaks.add(addr);
    send('break', { addr, on: true });
    showBreaks();
});
element('mem-read').addEventListener('click', () => {
    readMemory();
    focusScreen();
});
paneButtons();
showState(empty);
focusScreen();
for (const [name, message] of [
    ['policy', 'policy'],
    ['speed', 'speed'],
]) {
    element(name).addEventListener('change', (e) => {
        send(message, { [message]: e.target.value });
        focusScreen();
    });
}
