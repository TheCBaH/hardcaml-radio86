// The shim over the built module (make web-wasm), against the module's own exports.
// usage: RK86_MODULE=_build/web/rk86.mjs RK86_TEST_MODULE=_build/web/rk86-test.mjs \
//        node --test local/web/test/shim.test.mjs
import assert from 'node:assert/strict';
import { resolve } from 'node:path';
import { test } from 'node:test';
import { pathToFileURL } from 'node:url';

import { rk86Engine } from '../wasm/rk86_engine.mjs';

const factory = async (path) => (await import(pathToFileURL(resolve(path)))).default;
const createRk86 = await factory(process.env.RK86_MODULE);
const createTestRk86 = await factory(process.env.RK86_TEST_MODULE);
const zeros = '\0'.repeat(0x8000);

const load = async () => {
    const M = await createRk86();
    return { M, rk86: rk86Engine(M) };
};
const console_ = (rk86) => {
    const roles = rk86.roles().split(',');
    return rk86.create(1, [...roles.keys()], [0xf803], zeros);
};
const full = (rk86) => {
    const roles = rk86.roles().split(',');
    return rk86.create(0, [...roles.keys()], [], zeros);
};
const rawBatch = (M, h, clocks) => {
    const length = Number(M._rk86_run(h, BigInt(clocks), 0));
    const p = M._rk86_batch(h);
    return Buffer.from(M.HEAPU8.slice(p, p + length)).toString('latin1');
};
const varint = (n) => {
    let s = '';
    for (; n >= 0x80n; n >>= 7n) s += String.fromCharCode(Number(n & 0x7fn) | 0x80);
    return s + String.fromCharCode(Number(n));
};

test('a run moves the clock and returns a batch of its own', async () => {
    const { rk86 } = await load();
    const h = console_(rk86);
    assert.equal(rk86.cycle(h), 0);
    const first = rk86.run(h, 1000, 0);
    const copy = first.slice();
    const second = rk86.run(h, 1000, 0);
    assert.equal(rk86.cycle(h), 2000);
    assert.equal(first, copy);
    assert.notEqual(second, first);
    assert.equal(rk86.ram(h, 0x8000), -1);
    rk86.close(h);
});

test('a batch that grows the memory is read from the new heap', async () => {
    const { M, rk86 } = await load();
    const h = full(rk86);
    const other = full(rk86);
    const before = M.HEAPU8.buffer;
    const batch = rk86.run(h, 2_000_000, 0);
    assert.notEqual(M.HEAPU8.buffer, before);
    assert.equal(batch, rawBatch(M, other, 2_000_000));
    assert.equal(rk86.ram(h, 0), 0);
    rk86.close(h);
    rk86.close(other);
});

test('Home and Space, the first and last keys of the matrix, from two halves', async () => {
    const { M, rk86 } = await load();
    const h = console_(rk86);
    const raw = console_(rk86);
    rk86.run(h, 1000, 0);
    rk86.run(raw, 1000, 0);
    const keys = 0x8000_0000_0000_0001n;
    // the high half as an int of 32 bits has it: negative
    assert.equal(rk86.keys(h, 1000, 1, -0x8000_0000, 3), 0);
    assert.equal(M._rk86_action(raw, 1000n, 0, keys, 3n), 0);
    const batch = rk86.run(h, 1000, 0);
    assert.equal(batch, rawBatch(M, raw, 1000));
    assert.ok(batch.includes(varint(keys) + varint(3n)));
    rk86.close(h);
    rk86.close(raw);
});

test('a load is staged by its index', async () => {
    const { rk86 } = await load();
    const h = console_(rk86);
    const image = '\x3e\x2a'.padEnd(0x8000, '\0');
    assert.equal(rk86.stage(h, image, 'ab'.repeat(32)), 0);
    assert.equal(rk86.load(h, 0, 1), -1);
    rk86.run(h, 100, 0);
    assert.equal(rk86.load(h, 100, 0), 0);
    rk86.run(h, 40_000, 0);
    assert.equal(rk86.ram(h, 1), 0x2a);
    rk86.close(h);
});

test('what the shim refuses', async () => {
    const { rk86 } = await load();
    assert.throws(() => rk86.create(1, [], [], 'short'), RangeError);
    const h = console_(rk86);
    assert.throws(() => rk86.run(h, 2 ** 53, 0), RangeError);
    assert.throws(() => rk86.reset(h, -1), RangeError);
    assert.throws(() => rk86.keys(h, 0.5, 0, 0, 0), RangeError);
    rk86.close(h);
});

test('the stops of a run are reported as the module has them, and a break is range checked', async () => {
    const { M, rk86 } = await load();
    const h = full(rk86);
    assert.equal(rk86.hits(h), 0);
    rk86.run(h, 1000, 0x10);
    assert.equal(rk86.hits(h), M._rk86_stop_hits(h));
    assert.equal(rk86.hits(h), 0x10);
    rk86.run(h, 1, 0);
    assert.equal(rk86.hits(h), 0);
    assert.equal(rk86.setBreak(h, 0xffff, 1), 0);
    assert.equal(rk86.setBreak(h, 0x10000, 1), -1);
    assert.equal(rk86.setBreak(h, -1, 0), -1);
    rk86.close(h);
});

test('the monitor is read byte by byte, and the shadow flag follows the first read of it', async () => {
    const { M, rk86 } = await load();
    const h = console_(rk86);
    assert.equal(rk86.rom(h, 0x90), M._rk86_rom(h, 0x90));
    assert.equal(rk86.rom(h, 0x90), 0xf0);
    assert.equal(rk86.rom(h, 0x7ff), M._rk86_rom(h, 0x7ff));
    assert.equal(rk86.rom(h, 0x800), -1);
    assert.equal(rk86.shadowed(h), 1);
    rk86.run(h, 4000, 0);
    assert.equal(rk86.shadowed(h), 0);
    rk86.reset(h, 4000);
    rk86.run(h, 2, 0);
    assert.equal(rk86.shadowed(h), 1);
    rk86.close(h);
});

test('the clock of a test build moves forward', async () => {
    const rk86 = rk86Engine(await createTestRk86());
    const h = console_(rk86);
    // under the cold boot's RESET
    assert.equal(rk86.seed(h, 100), -1);
    rk86.run(h, 1000, 0);
    assert.equal(rk86.seed(h, 999), -1);
    assert.equal(rk86.seed(h, 2 ** 32), 0);
    assert.equal(rk86.cycle(h), 2 ** 32);
    rk86.run(h, 1000, 0);
    assert.equal(rk86.cycle(h), 2 ** 32 + 1000);
    rk86.close(h);
});

test('the site build cannot move it', async () => {
    const { rk86 } = await load();
    const h = console_(rk86);
    assert.throws(() => rk86.seed(h, 100), /not a test build/);
    rk86.close(h);
});
