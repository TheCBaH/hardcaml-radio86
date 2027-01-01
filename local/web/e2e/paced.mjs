// A game on the site at its default speed, from the worker's first clock: nothing passes a field over, so
// the frames the page got must be all those of the session. Writes <output>.tar, the frames before a clock
// as <output>.txt, and that clock as <output>.clock. They hold screens: a private directory.
// usage: node paced.mjs [--no-start] <site directory> <tape> <output>
//   --no-start leaves the game at its title, which must be refused.
// Exits with 4 when the guest is not in play at the end.
import assert from 'node:assert/strict';
import { writeFileSync } from 'node:fs';
import { parseArgs } from 'node:util';

import { inPlay } from '../test/play.mjs';
import { openSite } from './page.mjs';

const { values: options, positionals } = parseArgs({
    options: { 'no-start': { type: 'boolean', default: false } },
    allowPositionals: true,
});
const [site, tape, output] = positionals;
const start = !options['no-start'];
const second = 16e6;
const target = (start ? 8 : 4) * second;
const { open, problems, close } = await openSite(site);

async function run() {
    const page = await open('', { target });
    const until = (predicate, arg) =>
        page.waitForFunction(predicate, arg, { timeout: 600_000, polling: 20 });
    const reach = (seconds) =>
        until((clock) => Number(window.rk86Test.frames.at(-1)?.clock) >= clock, seconds * second);

    await reach(1);
    await page.selectOption('#tape', tape);
    if (start) {
        const keys = ['Space', 'ArrowLeft', 'ArrowRight', 'ArrowLeft', 'ArrowDown'];
        for (let t = 3, i = 0; t < 7; t += 0.4, i++) {
            await reach(t);
            await page.keyboard.down(keys[i % keys.length]);
            await reach(t + 0.2);
            await page.keyboard.up(keys[i % keys.length]);
        }
    }
    await until(() => window.rk86Test.reached);

    const seen = await page.evaluate(() => {
        const { reached, frames, workers, sent, errors } = window.rk86Test;
        const { rows, columns, codes } = frames[reached.frames - 1];
        return {
            reached,
            last: { rows, columns, codes: Array.from(codes) },
            text: window.rk86Test.record(reached.frames),
            workers: workers.length,
            sent: sent.map((m) => m.type),
            errors,
        };
    });
    if (!inPlay[tape]({ ...seen.last, codes: Uint8Array.from(seen.last.codes) })) {
        console.error(`paced ${tape}: not in play at the end`);
        return 4;
    }
    const [download] = await Promise.all([page.waitForEvent('download'), page.click('#export')]);
    await download.saveAs(`${output}.tar`);
    writeFileSync(`${output}.txt`, seen.text);
    writeFileSync(`${output}.clock`, `${seen.reached.cycle}\n`);

    assert.equal(seen.workers, 1, 'one worker');
    const used = new Set(seen.sent);
    assert.deepEqual([...used].sort(), ['hello', 'key', 'load'], 'no reset, debugger or speed');
    assert.deepEqual(seen.errors, []);
    assert.deepEqual(problems, []);
    console.log(`paced ${tape}: ${seen.reached.frames} frames before ${seen.reached.cycle}`);
    return 0;
}

try {
    process.exitCode = await run();
} finally {
    await close();
}
