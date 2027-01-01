// In the page of page.mjs: the clocks a second of a workload of play.mjs, or of the debugger's run, at full
// speed. The keys go to the worker as the page sends them, by the clocks of its frames.
import { budget, debuggerRun } from '../test/debugger.mjs';
import { inPlay, schedule } from '../test/play.mjs';

const test = window.rk86Test;
let id = 0;
const send = (message) => test.workers[0].postMessage({ id: ++id, ...message });

window.rk86Speed = (workload) =>
    new Promise((done, failed) => {
        const debugging = workload === 'debugger';
        const guest = debugging ? 'boot' : workload;
        const { actions, from, until } = schedule(guest);
        const run = debuggerRun(send, (ms, why) =>
            ms === null ? failed(new Error(why)) : done((1000 * budget) / ms),
        );
        const checked = (f, when) => inPlay[guest](f) || failed(new Error(`not in play ${when}`));
        let begun = null;
        test.workers[0].addEventListener('message', ({ data: m }) => {
            if (m.type === 'error') failed(new Error(m.text));
            if (debugging && begun) run.see(m);
        });
        test.onframe = (f) => {
            const clock = Number(f.clock);
            while (actions.length && clock >= actions[0].clock) send(actions.shift().message);
            if (!begun && clock >= from) {
                checked(f, 'at the start');
                begun = { clock, ms: performance.now() };
                if (debugging) run.enter();
            } else if (begun && !debugging && clock >= until) {
                const ms = performance.now() - begun.ms;
                checked(f, 'at the end');
                test.onframe = null;
                done((1000 * (clock - begun.clock)) / ms);
            }
        };
        send({ type: 'speed', speed: 'max' });
    });
