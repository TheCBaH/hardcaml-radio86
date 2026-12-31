// The debugger pane's text, from the messages of the worker (rk86-web/1): pure, for the page and its tests.

const digits = (n, width) =>
    n === null ? '-'.repeat(width) : n.toString(16).toUpperCase().padStart(width, '0');

const STOPS = [
    [0x01, 'watched fetch'],
    [0x02, 'PPI read'],
    [0x04, 'instruction'],
    [0x08, 'breakpoint'],
    [0x10, 'T-state'],
    [0x20, 'frame'],
];
const STEPS = { tstate: 'T-state', instr: 'instruction', frame: 'frame' };

export const stopNames = (mask) => STOPS.filter(([bit]) => mask & bit).map(([, name]) => name);

// the flag byte as S Z 0 AC 0 P 1 CY, a letter where the bit is set and a dot where it is not
export function flags(f) {
    if (f === null) return '--------';
    return Array.from('SZ0A0P1C', (name, i) => (f & (0x80 >> i) ? name : '.')).join('');
}

// the register rows [name, text] of a snapshot, or none
export function registers(snapshot) {
    if (!snapshot) return [];
    const { regs } = snapshot;
    const rows = ['a', 'b', 'c', 'd', 'e', 'h', 'l'].map((n) => [n.toUpperCase(), digits(regs[n], 2)]);
    rows.push(['F', `${digits(regs.f, 2)} ${flags(regs.f)}`]);
    rows.push(['SP', digits(regs.sp, 4)]);
    rows.push(['PC', digits(snapshot.pc, 4)]);
    return rows;
}

// why the machine stopped, in a sentence
export function reportText(report) {
    if (!report) return '';
    switch (report.kind) {
        case 'target':
            return `stopped: ${stopNames(report.stops).join(' + ')}`;
        case 'interrupted': {
            const step = report.target ? `${STEPS[report.target]} step` : 'run';
            return `stopped at breakpoint (${step} interrupted)`;
        }
        case 'exhausted':
            return `no stop within ${report.budget} clocks`;
        case 'paused':
            return 'paused';
        default:
            return '';
    }
}

// a byte of a Mem_data: two hex digits, IO where reading has effects, -- where the engine cannot tell
export const memoryCell = (byte, tag) => (tag === 0 ? digits(byte, 2) : tag === 1 ? 'IO' : '--');

// the rows of 16 from the first address of a Mem_data: [address, [[address, text]...]]
export function memoryRows(m, width = 16) {
    const rows = [];
    for (let i = 0; i < m.tags.length; i += width) {
        const cells = [];
        for (let j = i; j < Math.min(i + width, m.tags.length); j++) {
            cells.push([m.addr + j, memoryCell(m.bytes[j], m.tags[j])]);
        }
        rows.push([m.addr + i, cells]);
    }
    return rows;
}

export const address = (a) => digits(a, 4);

// the state line of a status: what the machine is doing, and how far a tier switch has come
export function stateText(status) {
    if (status.state === 'switching') return `switching tier ${Math.round(100 * status.progress)}%`;
    return status.state;
}

// a hexadecimal address of 0 to FFFF, or null
export function parseAddress(text) {
    const t = text.trim().replace(/^0x/i, '');
    if (!/^[0-9a-f]{1,4}$/i.test(t)) return null;
    return parseInt(t, 16);
}

// what an empty view says, until a step or a run fills it
export const HINTS = {
    registers: 'no registers yet: step or run to fill',
    trail: 'no instructions yet: step or run to fill',
    events: 'no events yet: step or run to fill',
};

// the lines of a view, or its hint when it has none
export const listText = (lines, hint) => (lines.length > 0 ? lines.join('\n') : hint);

// the label of the Debug button, and whether the pane is on show: it follows the tier, and a switch in
// flight is cancelled by the same button
export function debugButton(status) {
    const switching = status.state === 'switching';
    if (switching) return { label: 'Cancel', open: true };
    return status.tier === 'full'
        ? { label: 'Close debugger', open: true }
        : { label: 'Debug', open: false };
}
