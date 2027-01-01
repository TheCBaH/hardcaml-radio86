// The debugger's run that web-compare.sh times: from the prompt into the Full tier, then a fixed budget.
export const budget = 16_000_000;

// [see] is to be given each message of the worker; report(ms) gets the milliseconds of the run, or
// report(null, why)
export function debuggerRun(send, report) {
    let began = null;
    return {
        enter: () => send({ type: 'debug', on: true }),
        see(m) {
            if (m.type !== 'debug_state') return;
            if (began === null) {
                began = performance.now();
                send({ type: 'run', budget });
                return;
            }
            const ms = performance.now() - began;
            const { kind, budget: spent } = m.report ?? {};
            if (kind === 'exhausted' && spent === budget) report(ms);
            else report(null, `the debugger's run ended with ${kind} ${spent ?? ''}`);
        },
    };
}
