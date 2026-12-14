// Runs a program of local/web/engine/check, as js_of_ocaml or Melange builds it, over the module.
// usage: node run.mjs <rk86.mjs> <program> [argument...]
import { resolve } from 'node:path';
import { pathToFileURL } from 'node:url';

import { rk86Engine } from '../wasm/rk86_engine.mjs';

const [modulePath, program, ...args] = process.argv.slice(2);
const load = (path) => import(pathToFileURL(resolve(path)));
globalThis.rk86 = rk86Engine(await (await load(modulePath)).default());
globalThis.rk86Args = args;
await load(program);
