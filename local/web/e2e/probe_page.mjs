// In the page of page.mjs: the time from a keydown to the first frame that shows its effect and was drawn.
// The page draws only the newest frame of a repaint, and nothing without the atlas: a frame that came has
// not always been seen.
import { inPlay, probe } from '../test/play.mjs';

const { Screen } = await import(new URL('renderer.mjs', document.baseURI).href);
const test = window.rk86Test;
// the probe under way, and the page's screen once it has been drawn on
let current = null;
const page = { screen: null };

const frame = Screen.prototype.frame;
Screen.prototype.frame = function (f) {
    page.screen = this;
    const atlas = this.atlas;
    const drawn = frame.call(this, f);
    if (atlas && current?.began && current.drawn === null && current.met(f)) {
        current.drawn = performance.now() - current.began;
    }
    return drawn;
};

// from the keydown on, not from when the probe was set up
addEventListener(
    'keydown',
    () => {
        if (current && !current.began) current.began = performance.now();
    },
    { capture: true },
);

test.onframe = (f) => {
    if (!current) return;
    current.see(f);
    if (current.lost(f)) current.spoilt = true;
    if (current.began && current.message === null && current.met(f)) {
        current.message = performance.now() - current.began;
    }
};

window.rk86Probe = {
    page,
    playing: (workload) => test.frames.length > 0 && inPlay[workload](test.frames.at(-1)),
    // the key to press for the i-th probe, or null while the guest is not ready
    arm(workload, i) {
        const next = probe(workload, i, test.frames);
        current = next && { ...next, began: null, message: null, drawn: null, spoilt: false };
        return next?.key ?? null;
    },
    // null while the probe is open
    answer() {
        const { message, drawn, spoilt } = current;
        return drawn !== null || spoilt ? { message, drawn, spoilt: drawn === null } : null;
    },
    // what there is of an answer once its time is up
    close() {
        const { message, drawn } = current;
        current = null;
        return { message, drawn };
    },
};
