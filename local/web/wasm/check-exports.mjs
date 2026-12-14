// The module exports every function of the stub's C ABI and what exports.txt lists.
// usage: node check-exports.mjs <rk86.mjs> <exports.txt> <rk86_samples_stub.cpp>
import { readFileSync } from 'node:fs';
import { resolve } from 'node:path';
import { pathToFileURL } from 'node:url';

const [modulePath, listPath, stubPath] = process.argv.slice(2);
const listed = readFileSync(listPath, 'utf8').split('\n').filter(Boolean);
const stub = readFileSync(stubPath, 'utf8');
const abi = stub.slice(stub.indexOf('extern "C" {'), stub.indexOf('#ifdef RK86_TRAIN'));
const declared = [...abi.matchAll(/^[^\s/].*?\b(rk86_\w+)\(/gm)].map((m) => `_${m[1]}`);
const createRk86 = (await import(pathToFileURL(resolve(modulePath)))).default;
const module = await createRk86();

const failures = [];
if (declared.length === 0) failures.push('no functions found in the stub');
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
