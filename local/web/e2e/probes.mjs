// The time from a key to the first repaint that shows its effect, on the site at its default speed.
// usage: node probes.mjs [--expect general|live] <site directory> <workload> [<output>]
//   --expect is the path of its console rounds: exits with 3 when they took the other.
// Every key must be answered: one that is not ends the run with an error. The output is JSON, figures only.
import { writeFileSync } from 'node:fs';
import { parseArgs } from 'node:util';

import { PathError, checkPath, wrongPath } from '../test/path.mjs';
import { perStart, startKey } from '../test/play.mjs';
import { openSite, rounds } from './page.mjs';

const { values: options, positionals } = parseArgs({
    options: { expect: { type: 'string' } },
    allowPositionals: true,
});
const [site, workload, output] = positionals;
const wanted = 30;
// milliseconds, for all builds: twice the slowest answer of the build before the live round
const timeout = 4000;
// starts that the guest may spoil
const spare = 3;

const { open, problems, close } = await openSite(site);

async function started() {
    const page = await open('');
    const until = (predicate, arg) =>
        page.waitForFunction(predicate, arg, { timeout: 300_000, polling: 20 });
    const clock = () => page.evaluate(() => Number(window.rk86Test.frames.at(-1).clock));
    await until(() => window.rk86Test.lines().at(-1) === '-->');
    await page.evaluate(() => import('/web/e2e/probe_page.mjs'));
    if (workload !== 'boot') {
        await page.evaluate(() => {
            window.rk86Test.workers[0].addEventListener('message', ({ data: m }) => {
                if (m.type === 'note' && m.text.endsWith('the program started: game keys')) {
                    window.rk86Test.game = true;
                }
            });
        });
        await page.selectOption('#tape', workload);
        await until(() => window.rk86Test.game);
        // its title
        const from = await clock();
        await until((c) => Number(window.rk86Test.frames.at(-1).clock) >= c, from + 8e6);
        await page.keyboard.down(startKey[workload]);
        await until((w) => window.rk86Probe.playing(w), workload);
        await page.keyboard.up(startKey[workload]);
    }
    return { page, until };
}

// the frames of a released key and the next of the guest
const settle = async ({ page, until }) => {
    const n = await page.evaluate(() => window.rk86Test.frames.length);
    await until((n) => window.rk86Test.frames.length >= n + 3, n);
};

const answers = [];
let spoilt = 0;

// the probes of one start; false when the guest spoilt one
async function some(from, count) {
    const session = await started();
    const { page, until } = session;
    try {
        for (let i = from; i < from + count; i++) {
            if (workload === 'boot' && i > from && i % perStart.boot === 0) {
                await page.keyboard.press('Enter');
                await until(() => window.rk86Test.lines().at(-1) === '-->');
            }
            await settle(session);
            // not always at the same phase of the field
            await page.waitForTimeout((37 * i) % 97);
            const key = await until(([w, i]) => window.rk86Probe.arm(w, i), [workload, i - from]);
            const name = await key.jsonValue();
            await page.keyboard.down(name);
            const answer = await page
                .waitForFunction(() => window.rk86Probe.answer(), null, { timeout, polling: 5 })
                .then((a) => a.jsonValue())
                .catch(async () => ({ late: true, ...(await page.evaluate(() => window.rk86Probe.close())) }));
            await page.keyboard.up(name);
            if (answer.late) {
                const message = answer.message === null ? 'nor came' : `but came after ${answer.message} ms`;
                throw new Error(`probe ${i}: its effect was not drawn in ${timeout} ms, ${message}`);
            }
            if (answer.spoilt) return false;
            answers.push(answer);
        }
        if (options.expect) checkPath(options.expect, await rounds(page));
    } finally {
        await page.close();
    }
    return true;
}

const quantile = (of, p) => {
    const sorted = answers.map(of).sort((a, b) => a - b);
    return Number(sorted[Math.floor(p * (sorted.length - 1))].toFixed(1));
};

try {
    // the prompt needs no new start
    const batch = workload === 'boot' ? wanted : perStart[workload];
    while (answers.length < wanted) {
        const count = Math.min(batch, wanted - answers.length);
        if (!(await some(workload === 'boot' ? answers.length : 0, count)) && ++spoilt > spare) {
            throw new Error(`the guest spoilt ${spoilt} probes`);
        }
    }
    if (problems.length > 0) throw new Error(problems.join('\n'));
    const figures = {
        workload,
        sent: answers.length + spoilt,
        matched: answers.length,
        late: 0,
        spoilt,
        drawn: { p50: quantile((a) => a.drawn, 0.5), p95: quantile((a) => a.drawn, 0.95), max: quantile((a) => a.drawn, 1) },
        message: { p50: quantile((a) => a.message, 0.5), p95: quantile((a) => a.message, 0.95) },
    };
    if (output) writeFileSync(output, `${JSON.stringify(figures)}\n`);
    const { drawn, message } = figures;
    console.log(
        `probes ${workload}: ${figures.matched} of ${figures.sent} keys answered, ${spoilt} spoilt by the guest; ` +
            `drawn p50/p95/max ${drawn.p50}/${drawn.p95}/${drawn.max} ms, message ${message.p50}/${message.p95} ms`,
    );
} catch (e) {
    console.error(`probes ${workload}: ${e.message}`);
    process.exitCode = e instanceof PathError ? wrongPath : 1;
} finally {
    await close();
}
