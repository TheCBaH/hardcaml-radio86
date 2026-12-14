// The module exports every function of the stub's C ABI and what exports.txt lists. The functions
// under RK86_TEST are in a test build only, which exports.test.txt lists.
// usage: node check-exports.mjs <rk86.mjs> <rk86_samples_stub.cpp> <exports.txt> [<exports.test.txt>]
import { readFileSync } from 'node:fs';
import { resolve } from 'node:path';
import { pathToFileURL } from 'node:url';

const [modulePath, stubPath, listPath, testPath] = process.argv.slice(2);
const names = (path) => readFileSync(path, 'utf8').split('\n').filter(Boolean);
const listed = [listPath, testPath].filter(Boolean).flatMap(names);
const stub = readFileSync(stubPath, 'utf8');
const abi = stub.slice(stub.indexOf('extern "C" {'), stub.indexOf('#ifdef RK86_TRAIN'));
const functions = (text) =>
    [...text.matchAll(/^[^\s/].*?\b(rk86_\w+)\(/gm)].map((m) => `_${m[1]}`);
const testBlocks = /#ifdef RK86_TEST\n[\s\S]*?#endif\n/g;
const testOnly = functions((abi.match(testBlocks) ?? []).join(''));
const declared = functions(testPath ? abi : abi.replace(testBlocks, ''));
const createRk86 = (await import(pathToFileURL(resolve(modulePath)))).default;
const module = await createRk86();

const failures = [];
if (declared.length === 0) failures.push('no functions found in the stub');
if (testOnly.length === 0) failures.push('no test functions found in the stub');
if (!testPath)
    for (const name of testOnly)
        if (typeof module[name] === 'function') failures.push(`${name} is in the site build`);
for (const name of declared)
    if (!listed.includes(name)) failures.push(`${name} of the stub is not in exports.txt`);
for (const name of listed)
    if (typeof module[name] !== 'function') failures.push(`${name} is not exported`);
if (!(module.HEAPU8 instanceof Uint8Array)) failures.push('HEAPU8 is not exported');
if (failures.length) {
    console.error(failures.join('\n'));
    process.exit(1);
}
console.log(`check-exports: ${listed.length} functions`);
