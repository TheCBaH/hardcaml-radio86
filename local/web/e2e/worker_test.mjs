// The site's worker.mjs for tests, in its place (web-variant.sh): it may say which rounds the worker takes, and
// tells their counts to who asks on a channel that the page does not know. Never published.
import createRk86 from './rk86.mjs';
import { rk86Engine } from './rk86_engine.mjs';
import { start } from './worker_host.mjs';

const build = '@COMMIT@';
// true, false, or undefined for the worker's own default
const live = '@LIVE@';
const rounds = { general: 0, live: 0 };
const channel = new BroadcastChannel('rk86-rounds');
channel.onmessage = ({ data }) => data === 'rounds?' && channel.postMessage(rounds);
const onRound = (live) => rounds[live ? 'live' : 'general']++;
const program = () => import('./rk86_worker.js');
start(self, { createRk86, rk86Engine, program, build, live, onRound }).catch((e) =>
    self.postMessage({ type: 'error', text: String(e) }),
);
