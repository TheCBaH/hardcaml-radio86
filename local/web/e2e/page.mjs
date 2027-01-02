// The site in headless Chromium, and what its worker posts. The playwright of the image is found through
// NODE_PATH.
import { createRequire } from 'node:module';
import { fileURLToPath } from 'node:url';

import { serve } from './serve.mjs';

const { chromium } = createRequire(import.meta.url)('playwright');

// in the page: keeps what the worker posts
function tap(target) {
    const t = { frames: [], errors: [], status: null, statuses: 0, glyphs: null, exported: 0 };
    // what the page sent
    t.sent = [];
    // the clock of the first status at or after the target, and how many frames came before it: a round
    // posts its frames first, so they are all that ended by then
    t.reached = null;
    // a screen being waited for, as shown() gives it, and whether a frame has had it
    t.wanted = null;
    t.found = false;
    const hex = (bytes) => Array.from(bytes, (b) => b.toString(16).padStart(2, '0')).join('');
    // the codes of printable ASCII are their own; the rest are not looked for
    t.lines = () => {
        const f = t.frames.at(-1);
        if (!f) return [];
        return Array.from({ length: f.rows }, (_, row) =>
            String.fromCharCode(...f.codes.subarray(row * f.columns, (row + 1) * f.columns))
                .replace(/[^\x20-\x5f]/g, ' ')
                .trim(),
        ).filter((l) => l !== '');
    };
    // codes and attributes but for the underline, which the cursor blinks
    t.shown = (f) => `${hex(f.codes)} ${hex(f.attrs.map((a) => a & ~4))}`;
    // the first frames, those the last bundle covers if no number is given, as lines of Cells_log
    t.record = (count = t.exported) =>
        t.frames
            .slice(0, count)
            .map((f) => {
                const cursor = f.cursor ? f.cursor.join(',') : '-';
                const cells = `${hex(f.codes)} ${hex(f.attrs)}`;
                return `${f.clock} ${f.rows} ${f.columns} ${cursor} ${cells}\n`;
            })
            .join('');
    window.rk86Test = t;
    // the workers the page has made, the current one last
    t.workers = [];
    window.Worker = class extends Worker {
        postMessage(m) {
            t.sent.push(m);
            super.postMessage(m);
        }

        constructor(...args) {
            super(...args);
            t.workers.push(this);
            // a new worker's screen and status are its own
            t.frames = [];
            t.status = null;
            t.statuses = 0;
            this.addEventListener('message', ({ data: m }) => {
                if (m.type === 'frame') {
                    t.frames.push(m);
                    if (t.wanted && t.shown(m) === t.wanted) t.found = true;
                    t.onframe?.(m);
                }
                if (m.type === 'glyphs') t.glyphs = m;
                if (m.type === 'error') t.errors.push(m.text);
                if (m.type === 'bundle') t.exported = t.frames.length;
                if (m.type === 'status') {
                    t.status = m;
                    t.statuses++;
                    if (target && !t.reached && Number(m.cycle) >= target) {
                        t.reached = { cycle: m.cycle, frames: t.frames.length };
                    }
                }
            });
        }
    };
}

// the console rounds of the worker of a page of web-variant.sh, by path
export const rounds = (page) =>
    page.evaluate(
        () =>
            new Promise((done, failed) => {
                const channel = new BroadcastChannel('rk86-rounds');
                const late = setTimeout(() => failed(new Error('the worker does not count its rounds')), 10_000);
                channel.onmessage = ({ data }) => {
                    clearTimeout(late);
                    channel.close();
                    done(data);
                };
                channel.postMessage('rounds?');
            }),
    );

// the pages of a site directory, and what went wrong in them; the modules of local/web are at /web/ for the
// tests. [target] is a clock of the machine, for rk86Test.reached.
export async function openSite(site) {
    const modules = fileURLToPath(new URL('..', import.meta.url));
    const server = await serve({ '/hardcaml-radio86/': site, '/web/': modules });
    const base = `http://127.0.0.1:${server.address().port}/hardcaml-radio86/`;
    const browser = await chromium.launch();
    const problems = [];
    return {
        problems,
        async open(name, { target = null } = {}) {
            const page = await browser.newPage({ acceptDownloads: true, viewport: { width: 1600, height: 900 } });
            page.on('pageerror', (e) => problems.push(String(e)));
            page.on('console', (m) => m.type() === 'error' && problems.push(m.text()));
            page.on('response', (r) => r.status() >= 400 && problems.push(`${r.status()} ${r.url()}`));
            await page.addInitScript(tap, target);
            await page.goto(base + name);
            return page;
        },
        async close() {
            await browser.close();
            server.close();
        },
    };
}
