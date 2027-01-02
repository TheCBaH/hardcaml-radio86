// What the OCaml worker asks of its host, as globalThis.rk86Host, and the engine it drives, as
// globalThis.rk86. The scope is the worker's global one, or a test's stand-in for it. Only a test gives
// live and onRound, which are those of Worker.create.
function host(scope, build, early, { live, onRound }) {
    const yielded = [];
    const channel = new MessageChannel();
    channel.port1.onmessage = () => yielded.shift()();
    return {
        build,
        live,
        onRound,
        now: () => performance.now(),
        post: (message) => scope.postMessage(message),
        // the OCaml side gives bytes as a string of one byte a character
        bytes: (s) => Uint8Array.from(s, (c) => c.charCodeAt(0)),
        listen(receive) {
            scope.onmessage = (e) => receive(e.data);
            early.splice(0).forEach(receive);
        },
        defer(ms, f) {
            if (ms > 0) {
                setTimeout(f, ms);
            } else {
                yielded.push(f);
                channel.port2.postMessage(null);
            }
        },
        fetch(name, done) {
            const read = async () => {
                const response = await scope.fetch(name);
                if (!response.ok) throw new Error(`${name}: ${response.status}`);
                const bytes = new Uint8Array(await response.arrayBuffer());
                return Array.from(bytes, (b) => String.fromCharCode(b)).join('');
            };
            read().then(
                (s) => done(true, s),
                (e) => done(false, String(e)),
            );
        },
    };
}

export async function start(scope, { createRk86, rk86Engine, program, build = 'dev', live, onRound }) {
    // the page may send before the program listens
    const early = [];
    scope.onmessage = (e) => early.push(e.data);
    globalThis.rk86 = rk86Engine(await createRk86());
    globalThis.rk86Host = host(scope, build, early, { live, onRound });
    await program();
}
