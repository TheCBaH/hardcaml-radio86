// The site in headless Chromium: the page boots, takes keys, loses focus, loads the hosted tapes and
// exports its session. What it writes holds screens: a private directory.
// usage: node site.mjs <site directory> <directory with TETRIS1.reference and XONIX.reference>
// The playwright of the image is found through NODE_PATH.
import assert from 'node:assert/strict';
import { readFileSync, writeFileSync } from 'node:fs';
import { createRequire } from 'node:module';
import { join } from 'node:path';

import { keyLines } from '../test/session.mjs';
import { serve } from './serve.mjs';

const { chromium } = createRequire(import.meta.url)('playwright');
const [site, directory] = process.argv.slice(2);

// in the page: keeps what the worker posts
function tap() {
    const t = { frames: [], errors: [], status: null, statuses: 0, glyphs: null, exported: 0 };
    // what the page sent
    t.sent = [];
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
    // the frames the last bundle covers, as lines of Cells_log
    t.record = () =>
        t.frames
            .slice(0, t.exported)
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
                }
                if (m.type === 'glyphs') t.glyphs = m;
                if (m.type === 'error') t.errors.push(m.text);
                if (m.type === 'bundle') t.exported = t.frames.length;
                if (m.type === 'status') {
                    t.status = m;
                    t.statuses++;
                }
            });
        }
    };
}

// in the page: how many dots of the canvas differ from the newest frame in the atlas' glyphs, but for
// the underline's line, where the cursor blinks
async function wrongDots() {
    await new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(done)));
    const { glyphs: atlas, frames } = window.rk86Test;
    const frame = frames.at(-1);
    const canvas = document.getElementById('screen');
    const data = canvas.getContext('2d').getImageData(0, 0, canvas.width, canvas.height).data;
    const scale = canvas.width / (frame.columns * atlas.width);
    let wrong = 0;
    for (let i = 0; i < frame.rows * frame.columns; i++) {
        const code = frame.codes[i];
        const attr = frame.attrs[i];
        for (let line = 0; line < atlas.lines; line++) {
            if (line === atlas.underline) continue;
            const dots = code < 128 && !(attr & 1) ? atlas.rows[code * atlas.lines + line] : 0;
            for (let dot = 0; dot < atlas.width; dot++) {
                const x = ((i % frame.columns) * atlas.width + dot) * scale;
                const y = (Math.floor(i / frame.columns) * atlas.lines + line) * scale;
                const lit = data[4 * (y * canvas.width + x)] > 0x40;
                const inked = (dots >> (atlas.width - 1 - dot)) & 1;
                if (lit !== Boolean(inked ^ ((attr >> 1) & 1))) wrong++;
            }
        }
    }
    return wrong;
}

const server = await serve(site, '/hardcaml-radio86/');
const base = `http://127.0.0.1:${server.address().port}/hardcaml-radio86/`;
const browser = await chromium.launch();
const problems = [];

async function open(name) {
    const page = await browser.newPage({ acceptDownloads: true, viewport: { width: 1600, height: 900 } });
    page.on('pageerror', (e) => problems.push(String(e)));
    page.on('console', (m) => m.type() === 'error' && problems.push(m.text()));
    page.on('response', (r) => r.status() >= 400 && problems.push(`${r.status()} ${r.url()}`));
    await page.addInitScript(tap);
    await page.goto(base + name);
    return page;
}

const step = (what) => console.log(`site: ${what}`);

async function run() {
    const about = await open('about.html');
    const attribution = await about.textContent('main');
    for (const said of ['rk86.wasm', 'F890', 'tapes/XONIX.RK']) {
        assert.ok(attribution.includes(said), `about.html says ${said}`);
    }
    await about.close();

    const page = await open('');
    const until = (predicate, arg) =>
        page.waitForFunction(predicate, arg, { timeout: 600_000, polling: 100 });
    // what the page sent before the second status from now has been delivered
    const rounds = async () => {
        const n = await page.evaluate(() => window.rk86Test.statuses);
        await until((n) => window.rk86Test.statuses >= n + 2, n);
    };
    const prompt = () => until(() => window.rk86Test.lines().at(-1) === '-->');

    // the Export button's download, the frames it covers, and its key lines
    const exportSession = async (suffix = '') => {
        const [download] = await Promise.all([page.waitForEvent('download'), page.click('#export')]);
        assert.match(download.suggestedFilename(), /^rk86-session-\d+\.tar$/);
        const bundle = join(directory, `session${suffix}.tar`);
        await download.saveAs(bundle);
        const frames = await page.evaluate(() => window.rk86Test.record());
        writeFileSync(join(directory, `frames${suffix}.txt`), frames);
        return keyLines(readFileSync(bundle));
    };

    // the build's name, and typing with nothing clicked
    await until(() => / [0-9a-f]{40}$/.test(document.getElementById('note').textContent));
    const focused = () => page.evaluate(() => document.activeElement.id);
    assert.equal(await focused(), 'screen');
    await prompt();
    await page.keyboard.press('q');
    await until(() => window.rk86Test.lines().at(-1) === '-->Q');
    await page.keyboard.press('Enter');
    await prompt();
    step('typed without a click');

    // to a control by the keyboard, and its keys are not the machine's
    const to = async (id) => {
        await page.keyboard.press('Shift+Tab');
        assert.equal(await focused(), 'tape');
        for (let i = 0; i < 4 && (await focused()) !== id; i++) await page.keyboard.press('Tab');
        assert.equal(await focused(), id);
    };
    const typed = () =>
        page.evaluate(() => window.rk86Test.sent.filter((m) => m.type === 'key' && m.down));
    const pressed = async (id, key) => {
        await to(id);
        const before = (await typed()).map((m) => m.code);
        await page.keyboard.press(key);
        assert.deepEqual((await typed()).map((m) => m.code), before, `${key} on ${id}`);
        assert.equal(await focused(), 'screen', 'the control gave the focus back');
    };
    await pressed('reset', 'Space');
    assert.ok(await page.evaluate(() => window.rk86Test.sent.some((m) => m.type === 'reset')));
    step('pressed Reset by the keyboard');

    await page.selectOption('#speed', 'max');
    await prompt();
    // the font's glyphs are fetched while the machine runs
    await until(() => window.rk86Test.glyphs);
    assert.equal(await page.evaluate(() => window.rk86Test.glyphs.rows.length), 1280);
    assert.equal(await page.evaluate(wrongDots), 0, 'the canvas shows the frame');
    step('booted');

    // the debugger: the machine goes to the Full tier where it is, and stops there
    await page.selectOption('#speed', '100');
    await pressed('debug', 'Enter');
    await until(() => window.rk86Test.status.tier === 'full' && window.rk86Test.status.state === 'paused');
    assert.ok(await page.isVisible('#pane'));
    assert.equal(await page.textContent('#debug'), 'Close debugger');
    // entering the debugger stepped one instruction, so that the views have something in them
    await page.waitForSelector('#regs th');
    assert.match(await page.textContent('#regs tr:last-child td'), /^[0-9A-F]{4}$/);
    await until(() => /^stopped: instruction/.test(document.getElementById('report').textContent));
    const text = (id) => page.textContent(`#${id}`);
    assert.match(await text('trail'), /^[0-9A-F]{4} {2}[0-9a-f]{2}( [0-9a-f]{2})* {2}[^?\s]/, 'the trail has a disassembled line');
    assert.doesNotMatch(await text('trail'), /\?|step or run/);
    const events = await text('events');
    assert.match(events, /^CPU +@\d+/m);
    assert.doesNotMatch(events, /step or run/);
    step('switched to the Full tier');

    // the pane is beside the screen, and both are on the page at once
    const canvas = await page.locator('#screen').boundingBox();
    const pane = await page.locator('#pane').boundingBox();
    assert.equal(canvas.width, 936);
    assert.ok(pane.x >= canvas.x + canvas.width, 'the pane is to the right of the screen');
    assert.ok(pane.x + pane.width <= 1600 && pane.y >= 0 && pane.y + pane.height <= 900, 'the pane is in the viewport');
    assert.ok(canvas.x >= 0 && canvas.y >= 0 && canvas.y + canvas.height <= 900, 'the screen is in the viewport');
    step('laid out the pane beside the screen');

    const lines = () => page.evaluate(() => document.getElementById('trail').textContent.split('\n').length);
    const before = await lines();
    await page.click('#step-instr');
    await until((n) => document.getElementById('trail').textContent.split('\n').length > n, before);
    assert.match(await page.textContent('#report'), /^stopped: instruction/);
    await page.click('#run');
    await until(() => window.rk86Test.status.state === 'running' && window.rk86Test.status.tier === 'full');
    await page.click('#pause');
    await until(() => document.getElementById('report').textContent === 'paused');
    await page.fill('#break-addr', 'F800');
    await page.click('#break-add');
    assert.equal(await page.locator('#breaks button[data-break="F800"]').count(), 1);
    await page.click('#breaks button[data-break="F800"]');
    assert.equal(await page.locator('#breaks button').count(), 0);
    step('stepped, ran and paused');

    // RAM ends at 7FFF: the physical view has nothing after it, and the CPU reads I/O there
    const cell = (addr) => page.textContent(`#mem [data-addr="${addr}"]`);
    await page.fill('#mem-addr', '7FF8');
    await page.fill('#mem-len', '16');
    await page.selectOption('#mem-view', 'physical');
    await page.click('#mem-read');
    await page.waitForSelector('#mem [data-addr="8000"]');
    assert.match(await cell('7FFF'), /^[0-9A-F]{2}$/);
    assert.equal(await cell('8000'), '--');
    await page.selectOption('#mem-view', 'cpu');
    await page.click('#mem-read');
    await until(() => document.querySelector('#mem [data-addr="8000"]')?.textContent === 'IO');
    assert.match(await cell('7FFF'), /^[0-9A-F]{2}$/);
    step('read the memory across 7FFF');

    // the Close button turns the debugger off: the pane goes, the label returns, and the machine runs
    await page.click('#close');
    await until(() => window.rk86Test.status.tier === 'console' && window.rk86Test.status.state === 'running');
    assert.ok(await page.isHidden('#pane'));
    assert.equal(await page.textContent('#debug'), 'Debug');
    step('closed the debugger');

    // the Debug button opens it again, with the views empty until the step, and closes it
    await page.click('#debug');
    await until(() => window.rk86Test.status.tier === 'full' && window.rk86Test.status.state === 'paused');
    assert.ok(await page.isVisible('#pane'));
    await until(() => /^[0-9A-F]{4} {2}/.test(document.getElementById('trail').textContent));
    await page.click('#debug');
    await until(() => window.rk86Test.status.tier === 'console' && window.rk86Test.status.state === 'running');
    assert.ok(await page.isHidden('#pane'));
    assert.equal(await page.textContent('#debug'), 'Debug');
    await page.evaluate(() => document.activeElement.blur());
    await page.selectOption('#speed', 'max');
    await prompt();
    step('left the Full tier');

    for (const key of ['d', '0', ',', '3', 'f', 'f', 'Enter']) await page.keyboard.press(key);
    await until(() => {
        const lines = window.rk86Test.lines();
        return lines.some((l) => l.startsWith('03F0')) && lines.at(-1) === '-->';
    });
    assert.equal(await page.evaluate(wrongDots), 0, 'the canvas shows the dump');
    step('typed a command');

    // a worker that says the engine failed: Reset starts another, which boots
    await page.click('#debug');
    await until(() => window.rk86Test.status.state === 'paused');
    await page.fill('#break-addr', 'F800');
    await page.click('#break-add');
    const post = (worker, state) =>
        page.evaluate(
            ([worker, state]) => {
                const data = { type: 'status', cycle: '0', rate: 0, tier: 'full', policy: 'monitor', state };
                window.rk86Test.workers.at(worker).dispatchEvent(new MessageEvent('message', { data }));
            },
            [worker, state],
        );
    await post(-1, 'failed');
    assert.match(await page.textContent('#note'), /Reset starts it again/);
    await page.click('#reset');
    await page.waitForFunction(() => window.rk86Test.workers.length === 2, null, { timeout: 30_000 });
    await prompt();
    await until(() => window.rk86Test.glyphs && window.rk86Test.status.tier === 'console');
    assert.ok(await page.isHidden('#pane'));
    assert.equal(await page.locator('#breaks button').count(), 0);
    assert.equal(await page.evaluate(wrongDots), 0, 'the canvas shows the new frame');
    // the old worker is not heard
    await post(0, 'failed');
    assert.doesNotMatch(await page.textContent('#status'), /failed/);
    step('recovered from a failed engine');

    await page.selectOption('#policy', 'game');
    await until(() => window.rk86Test.status.policy === 'game');
    await page.keyboard.down('a');
    await until(() => window.rk86Test.lines().at(-1).includes('A'));
    // headless Chromium keeps its focus: the event is what the page listens for
    await page.evaluate(() => window.dispatchEvent(new Event('blur')));
    await rounds();
    // A went down, and up again with the focus: the browser still holds it
    assert.deepEqual((await exportSession('-blur')).slice(-2), [
        '0000000200000000 0',
        '0000000000000000 0',
    ]);
    await page.keyboard.up('a');
    step('held a key and lost the focus');

    // open, step, close and open again while the game runs: the export below replays through it
    const inTheGame = async () => {
        const clock = () => page.evaluate(() => Number(window.rk86Test.status.cycle));
        const inState = (tier, state) =>
            until(
                ([tier, state]) =>
                    window.rk86Test.status.tier === tier && window.rk86Test.status.state === state,
                [tier, state],
            );
        const trail = () => page.textContent('#trail');
        for (const round of ['opened', 'opened again']) {
            const before = await clock();
            await page.click('#debug');
            await inState('full', 'paused');
            await until(() => /^[0-9A-F]{4} {2}/.test(document.getElementById('trail').textContent));
            assert.ok((await clock()) >= before, 'the machine did not start over');
            assert.match(await page.textContent('#regs tr:last-child td'), /^[0-9A-F]{4}$/);
            const lines = (await trail()).split('\n').length;
            await page.click('#step-instr');
            await until((n) => document.getElementById('trail').textContent.split('\n').length > n, lines);
            await page.click('#debug');
            await inState('console', 'running');
            assert.ok(await page.isHidden('#pane'));
            const closed = await clock();
            await until((c) => Number(window.rk86Test.status.cycle) > c, closed);
            step(`${round} the debugger in the game`);
        }
    };

    // the screens of the native runs that have the tapes as their image from power on
    for (const tape of ['TETRIS1', 'XONIX']) {
        const [, , , , codes, attrs] = readFileSync(join(directory, `${tape}.reference`), 'utf8')
            .trim()
            .split(' ');
        const plain = attrs.replace(/../g, (a) =>
            (parseInt(a, 16) & ~4).toString(16).padStart(2, '0'),
        );
        await page.evaluate((screen) => {
            window.rk86Test.wanted = screen;
            window.rk86Test.found = false;
        }, `${codes} ${plain}`);
        await page.selectOption('#tape', tape);
        await until(() => window.rk86Test.found);
        step(`loaded ${tape}`);
        if (tape === 'TETRIS1') await inTheGame();
    }

    await exportSession();
    step('exported the session');

    assert.deepEqual(await page.evaluate(() => window.rk86Test.errors), []);
    assert.deepEqual(problems, []);
}

try {
    await run();
} catch (e) {
    console.error(problems.join('\n'));
    throw e;
} finally {
    await browser.close();
    server.close();
}
