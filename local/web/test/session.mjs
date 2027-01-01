// The key lines of an exported bundle's session log, "<matrix> <modifiers>": what the guest's
// keyboard was given.
export function keyLines(tar) {
    const bytes = Buffer.from(tar);
    for (let at = 0; bytes[at]; ) {
        const field = (o, n) => bytes.toString('latin1', at + o, at + o + n).replace(/\0.*$/s, '');
        const size = parseInt(field(124, 12), 8);
        if (field(0, 100) === 'session.log') {
            return bytes
                .toString('latin1', at + 512, at + 512 + size)
                .split('\n')
                .map((l) => l.split(' '))
                .filter((w) => w[1] === 'keys')
                .map((w) => `${w[2]} ${w[3]}`);
        }
        at += 512 * (1 + Math.ceil(size / 512));
    }
    throw new Error('no session.log');
}

const hex = (bytes) => Buffer.from(bytes).toString('hex');

// a frame as Cells_log writes one
export const line = (f) =>
    [f.clock, f.rows, f.columns, f.cursor ? f.cursor.join(',') : '-', hex(f.codes), hex(f.attrs)]
        .join(' ');
