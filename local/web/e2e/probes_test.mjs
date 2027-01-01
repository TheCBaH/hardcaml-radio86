// What a probe takes for an answer: frames handed to the page while the debugger holds the machine, so that
// no others come.
// usage: node probes_test.mjs <site directory>
import assert from 'node:assert/strict';

import { openSite } from './page.mjs';

const { open, close } = await openSite(process.argv[2]);

try {
    const page = await open('');
    const until = (predicate) => page.waitForFunction(predicate, null, { timeout: 300_000, polling: 20 });
    await until(() => window.rk86Test.lines().at(-1) === '-->' && window.rk86Test.glyphs);
    await page.evaluate(() => import('/web/e2e/probe_page.mjs'));
    // so that the probes know the page's screen
    await until(() => window.rk86Probe.page.screen);
    await page.click('#debug');
    await until(() => window.rk86Test.status.state === 'paused');

    await page.evaluate(() => {
        const { frames, workers, glyphs } = window.rk86Test;
        const plain = frames.at(-1);
        const at = plain.codes.findLastIndex((c) => c === 0x3e);
        const codes = plain.codes.slice();
        codes[at + 1] = 'Q'.charCodeAt(0);
        const hand = (data) => workers[0].dispatchEvent(new MessageEvent('message', { data }));
        window.hand = {
            match: () => hand({ ...plain, codes }),
            other: () => hand(plain),
            glyphs: () => hand(glyphs),
        };
    });
    const press = async () => {
        await page.evaluate(() => window.hand.other());
        assert.equal(await page.evaluate(() => window.rk86Probe.arm('boot', 0)), 'q');
        await page.keyboard.down('q');
        await page.keyboard.up('q');
    };
    const repaint = () =>
        page.evaluate(() => new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(done))));
    const answer = () => page.evaluate(() => window.rk86Probe.answer());

    // a frame that another replaced before the repaint came, but was not seen
    await press();
    await page.evaluate(() => {
        window.hand.match();
        window.hand.other();
    });
    await repaint();
    assert.equal(await answer(), null, 'a frame that was not drawn is no answer');
    const open_ = await page.evaluate(() => window.rk86Probe.close());
    assert.equal(typeof open_.message, 'number', 'its message was seen');
    assert.equal(open_.drawn, null);

    // the same, and the effect again later
    await press();
    await page.evaluate(() => {
        window.hand.match();
        window.hand.other();
    });
    await repaint();
    await page.waitForTimeout(200);
    assert.equal(await answer(), null);
    await page.evaluate(() => window.hand.match());
    await repaint();
    const later = await answer();
    assert.ok(later.drawn >= later.message + 200, 'the answer is the later frame');

    // nothing is drawn without the glyphs
    await press();
    await page.evaluate(() => {
        window.rk86Probe.page.screen.atlas = null;
        window.hand.match();
    });
    await repaint();
    await page.waitForTimeout(200);
    assert.equal(await answer(), null, 'a frame without the glyphs is no answer');
    await page.evaluate(() => window.hand.glyphs());
    const drawn = await answer();
    assert.ok(drawn.drawn >= drawn.message + 200, 'the answer is the frame with the glyphs');
    console.log('probes test: an answer is a frame that was drawn');
} finally {
    await close();
}
