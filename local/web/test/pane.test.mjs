import assert from 'node:assert/strict';
import test from 'node:test';

import {
    address,
    debugButton,
    flags,
    HINTS,
    listText,
    memoryRows,
    parseAddress,
    registers,
    reportText,
    stateText,
    stopNames,
} from '../app/pane.mjs';

const regs = { a: 0x12, b: 0, c: 0xff, d: 1, e: 2, h: 0x76, l: 0xff, f: 0x46, sp: 0x76ff, pc: 0xf800 };

test('registers and flags', () => {
    const rows = registers({ regs, pc: 0xf803, raw_pc: 0xf804, cycle: '5', epoch: 1 });
    assert.deepEqual(rows.map(([n, t]) => `${n}=${t}`), [
        'A=12',
        'B=00',
        'C=FF',
        'D=01',
        'E=02',
        'H=76',
        'L=FF',
        'F=46 .Z...P1.',
        'SP=76FF',
        'PC=F803',
    ]);
    assert.equal(flags(0xff), 'SZ0A0P1C');
    assert.equal(flags(0x02), '......1.');
    assert.deepEqual(registers(null), []);
    const unknown = Object.fromEntries(Object.keys(regs).map((k) => [k, null]));
    assert.equal(registers({ regs: unknown, pc: 0, raw_pc: null, cycle: '0', epoch: 0 })[7][1], '-- --------');
});

test('why it stopped', () => {
    assert.deepEqual(stopNames(0x1c), ['instruction', 'breakpoint', 'T-state']);
    assert.equal(reportText({ kind: 'target', stops: 0x04 }), 'stopped: instruction');
    assert.equal(
        reportText({ kind: 'interrupted', target: 'frame', by: 8 }),
        'stopped at breakpoint (frame step interrupted)',
    );
    assert.equal(
        reportText({ kind: 'interrupted', target: null, by: 8 }),
        'stopped at breakpoint (run interrupted)',
    );
    assert.equal(reportText({ kind: 'exhausted', budget: 99 }), 'no stop within 99 clocks');
    assert.equal(reportText({ kind: 'paused' }), 'paused');
    assert.equal(reportText(null), '');
});

test('memory: bytes, I/O and what cannot be read', () => {
    // the CPU's read of 0FFF-1000 with an engine that does not know the shadow, and RAM of zeros
    const low = { addr: 0x0fff, view: 'cpu', bytes: Uint8Array.of(0, 0), tags: Uint8Array.of(2, 0) };
    const [[, cells]] = memoryRows(low);
    assert.deepEqual(cells, [
        [0x0fff, '--'],
        [0x1000, '00'],
    ]);
    // RAM then nothing in the physical view; RAM then I/O in the CPU's
    const edge = { bytes: Uint8Array.of(0xa5, 0), tags: Uint8Array.of(0, 2), addr: 0x7fff };
    assert.deepEqual(memoryRows({ ...edge, view: 'physical' })[0][1].map(([, t]) => t), ['A5', '--']);
    assert.deepEqual(
        memoryRows({ ...edge, view: 'cpu', tags: Uint8Array.of(0, 1) })[0][1].map(([, t]) => t),
        ['A5', 'IO'],
    );
    // rows of 16 from the address asked for
    const long = { addr: 0x7ff8, view: 'cpu', bytes: new Uint8Array(20), tags: new Uint8Array(20) };
    const rows = memoryRows(long);
    assert.deepEqual(rows.map(([a, c]) => [address(a), c.length]), [
        ['7FF8', 16],
        ['8008', 4],
    ]);
});

test('the state line and addresses', () => {
    assert.equal(stateText({ state: 'switching', progress: 0.256 }), 'switching tier 26%');
    assert.equal(stateText({ state: 'paused' }), 'paused');
    assert.equal(stateText({ state: 'failed' }), 'failed');
    assert.equal(parseAddress(' 7fff '), 0x7fff);
    assert.equal(parseAddress('0xF800'), 0xf800);
    assert.equal(parseAddress('10000'), null);
    assert.equal(parseAddress(''), null);
    assert.equal(parseAddress('xyz'), null);
});

test('the Debug button follows the tier and a switch', () => {
    assert.deepEqual(debugButton({ tier: 'console', state: 'running' }), { label: 'Debug', open: false });
    assert.deepEqual(debugButton({ tier: 'console', state: 'switching' }), { label: 'Cancel', open: true });
    assert.deepEqual(debugButton({ tier: 'full', state: 'switching' }), { label: 'Cancel', open: true });
    for (const state of ['paused', 'running', 'stepping']) {
        assert.deepEqual(debugButton({ tier: 'full', state }), { label: 'Close debugger', open: true });
    }
});

test('an empty view says how to fill it', () => {
    assert.equal(listText([], HINTS.trail), 'no instructions yet: step or run to fill');
    assert.equal(listText(['FAE1  21  lxi'], HINTS.trail), 'FAE1  21  lxi');
    assert.equal(listText(['a', 'b'], HINTS.events), 'a\nb');
    for (const hint of Object.values(HINTS)) assert.match(hint, /step or run to fill$/);
});
