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

// Keys whose effect on the screen is certain and local. probe(workload, i, frames) is the i-th, given the
// frames so far: the key and, of a frame that comes later, whether it shows the effect. It is null while
// the guest is not ready for it. [see] is to be given every frame once, in order; [met] may be asked of any
// of those. [lost] says that the guest spoilt the probe by itself.
const ready = (workload, frames) => frames.length >= 2 && inPlay[workload](frames.at(-1));
const never = () => false;
const same = (a, b) => JSON.stringify(a) === JSON.stringify(b);

// the piece that falls, which has a code of its own; it is drawn a part at a time
const piece = (f) => where(f, 0x7f);
const letters = 'qwertyuiop';

const probes = {
    // a letter's echo at the prompt: the line has the letters of the probes before
    boot(i, frames) {
        const typed = letters.slice(0, i % letters.length).toUpperCase();
        const key = letters[i % letters.length];
        const line = `-->${typed}`;
        if (frames.length === 0 || lastLine(frames.at(-1)) !== line) return null;
        const met = (f) => lastLine(f) === line + key.toUpperCase();
        return { key, see() {}, met, lost: never };
    },
    // the whole piece a column to one side, whatever it fell in the meantime
    TETRIS1(i, frames) {
        if (!ready('TETRIS1', frames)) return null;
        const from = piece(frames.at(-1));
        if (from.length === 0 || !same(from, piece(frames.at(-2))) || from[0][0] > 15) return null;
        const side = i % 2 === 0 ? -1 : 1;
        const met = (f) => {
            const to = piece(f);
            if (to.length !== from.length) return false;
            const fell = to[0][0] - from[0][0];
            return (
                fell >= 0 &&
                to.every(([row, column], k) => row === from[k][0] + fell && column === from[k][1] + side)
            );
        };
        return { key: side < 0 ? 'ArrowLeft' : 'ArrowRight', see() {}, met, lost: never };
    },
    // the marker runs along the upper edge until a key turns it: it is then behind the farthest
    // place it had
    XONIX(i, frames) {
        if (!ready('XONIX', frames)) return null;
        const at = (f) => marker(f)[0];
        const left = lives(frames.at(-1));
        const side = i % 2 === 0 ? -1 : 1;
        let [row, farthest] = at(frames.at(-1));
        const alive = (f) => inPlay.XONIX(f) && lives(f) === left;
        return {
            key: side < 0 ? 'ArrowLeft' : 'ArrowRight',
            see(f) {
                if (alive(f) && (at(f)[1] - farthest) * side < 0) farthest = at(f)[1];
            },
            met: (f) => alive(f) && at(f)[0] === row && (at(f)[1] - farthest) * side > 0,
            lost: (f) => lives(f) !== left,
        };
    },
};
export const probe = (workload, i, frames) => probes[workload](i, frames);

// how many probes a start of the workload is good for: then the line is full, the piece is low, or what
// runs along the edge of XONIX has come to the marker
export const perStart = { boot: letters.length, TETRIS1: 30, XONIX: 10 };
// the key that starts a game: the slowest class of TETRIS1
export const startKey = { TETRIS1: '1', XONIX: ' ' };
