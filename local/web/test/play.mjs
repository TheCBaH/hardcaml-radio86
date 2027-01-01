// The workloads of the comparisons: the keys that reach them, and what tells that the guest is at the
// prompt or in a game, and not at a title. Positions and codes only, never a screen. Node and the page both
// use this file.

// what is asked of a frame of the worker, { rows, columns, codes }
const code = (f, row, column) => f.codes[row * f.columns + column];
const where = (f, wanted) => {
    const found = [];
    f.codes.forEach((c, i) => {
        if (c === wanted) found.push([Math.floor(i / f.columns), i % f.columns]);
    });
    return found;
};
const digit = (c, low, high) => c >= 0x30 + low && c <= 0x30 + high;

// the last row with anything in it, trimmed
export function lastLine(f) {
    for (let row = f.rows - 1; row >= 0; row--) {
        const codes = f.codes.subarray(row * f.columns, (row + 1) * f.columns);
        const line = String.fromCharCode(...codes).replace(/[^\x21-\x7e]/g, ' ').trim();
        if (line !== '') return line;
    }
    return '';
}

// the marker of XONIX, once anywhere, and the lives that are left
const marker = (f) => where(f, 0x17);
const lives = (f) => code(f, 29, 63);

export const inPlay = {
    boot: (f) => lastLine(f) === '-->',
    // the class is asked for on the title, and stands there from the start of a game
    TETRIS1: (f) => digit(code(f, 24, 27), 1, 8),
    XONIX: (f) => marker(f).length === 1 && digit(lives(f), 1, 9),
};

// What a workload does, in seconds of the machine, and the interval that is measured. A game is loaded at the
// prompt and started by Space, then has a move every 0.3 s.
const second = 16e6;
const moves = ['ArrowLeft', 'ArrowRight', 'ArrowDown', 'ArrowUp'];

export function schedule(workload, { start = true } = {}) {
    if (!(workload in inPlay)) throw new Error(`no workload ${workload}`);
    const game = workload !== 'boot';
    const actions = [];
    const at = (seconds, message) => actions.push({ clock: seconds * second, message });
    if (game) {
        at(1, { type: 'load', tape: workload });
        // any key starts TETRIS1
        for (let i = 0; start && i < 14; i++) {
            const t = 2 + 0.3 * i;
            const [code, key] = i < 3 ? ['Space', ' '] : [moves[i % 4], moves[i % 4]];
            for (const down of [true, false]) {
                const message = { type: 'key', down, code, key, shift: false, ctrl: false };
                at(down ? t : t + 0.15, message);
            }
        }
    }
    const from = (game ? 3.5 : 1) * second;
    return { actions, from, until: from + 2 * second };
}
