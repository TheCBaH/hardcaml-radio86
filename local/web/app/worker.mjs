// The module worker of the site, with the engine and the OCaml bundle next to it.
import createRk86 from './rk86.mjs';
import { rk86Engine } from './rk86_engine.mjs';
import { start } from './worker_host.mjs';

// web-site.sh writes the commit
const build = '@COMMIT@';
start(self, { createRk86, rk86Engine, program: () => import('./rk86_worker.js'), build }).catch((e) =>
    self.postMessage({ type: 'error', text: String(e) }),
);
