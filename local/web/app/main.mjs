// The page: the worker's frames on the canvas and its status, and the keyboard and controls as
// messages to it (rk86-web/1).
import { download } from './download.mjs';
import { Screen } from './renderer.mjs';

const element = (id) => document.getElementById(id);
const screen = new Screen(element('screen'));
const worker = new Worker(new URL('./worker.mjs', import.meta.url), { type: 'module' });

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
            screen.frame(pending);
            pending = null;
        });
    }
    pending = frame;
}

const receive = {
    ready: (m) => note(`${m.backend} ${m.build}`),
    glyphs: (m) => screen.glyphs(m),
    frame: draw,
    status(m) {
        const seconds = (Number(m.cycle) / 16e6).toFixed(1);
        element('status').textContent =
            `${seconds} s  ${Math.round(100 * m.rate)}%  ${m.state}  keys: ${m.policy}`;
        if (document.activeElement !== element('policy')) element('policy').value = m.policy;
    },
    bundle(m) {
        download(m, document);
        note(`saved ${m.name}`);
    },
    note: (m) => note(m.text),
    error: (m) => note(m.text, true),
};
worker.onmessage = (e) => receive[e.data.type]?.(e.data);
worker.onerror = (e) => note(e.message || 'the worker failed', true);
send('hello', { version: 'rk86-web/1' });

// what the browser keeps for itself
const browsers = (e) => e.metaKey || e.key === 'F11' || e.key === 'F12';

function key(down, e) {
    request('key', {
        down,
        code: e.code,
        key: e.key,
        shift: e.shiftKey,
        ctrl: e.ctrlKey,
    });
}

addEventListener('keydown', (e) => {
    if (browsers(e) || e.target.matches?.('select')) return;
    e.preventDefault();
    key(true, e);
});
// every release is passed on, so that no key stays down
addEventListener('keyup', (e) => {
    if (!browsers(e)) e.preventDefault();
    key(false, e);
});
addEventListener('blur', () => request('blur'));
document.addEventListener('visibilitychange', () => {
    if (document.hidden) request('blur');
});

// a control gives the keyboard back to the machine
element('tape').addEventListener('change', (e) => {
    if (e.target.value) request('load', { tape: e.target.value });
    e.target.value = '';
    e.target.blur();
});
element('reset').addEventListener('click', (e) => {
    request('reset');
    e.currentTarget.blur();
});
element('export').addEventListener('click', (e) => {
    request('export');
    e.currentTarget.blur();
});
for (const [name, message] of [
    ['policy', 'policy'],
    ['speed', 'speed'],
]) {
    element(name).addEventListener('change', (e) => {
        send(message, { [message]: e.target.value });
        e.target.blur();
    });
}
