// The paired ratios of web-compare.sh's results, as a table: how many times the candidate is as fast as the
// baseline, or as quick to answer a key. Above 1 is better.
// usage: node ratios.mjs <results.jsonl> <pairs>
import { readFileSync } from 'node:fs';

const [path, pairs] = process.argv.slice(2);
const runs = readFileSync(path, 'utf8').trim().split('\n').map((l) => JSON.parse(l));
const median = (l) => {
    const s = [...l].sort((a, b) => a - b);
    const half = s.length >> 1;
    return s.length % 2 ? s[half] : (s[half - 1] + s[half]) / 2;
};

// a figure of a run, whether more of it is better, and how it is printed
const mega = (v) => `${(v / 1e6).toFixed(2)} M/s`;
const ms = (v) => `${v.toFixed(1)} ms`;
const measures = {
    node: [
        ['speed', (f) => f.rate, true, mega],
        ['turn with a field end, p50', (f) => f.field?.p50, false, ms],
        ['turn with a field end, p95', (f) => f.field?.p95, false, ms],
    ],
    chromium: [['speed', (f) => f.rate, true, mega]],
    keys: [
        ['key p50', (f) => f.drawn.p50, false, ms],
        ['key p95', (f) => f.drawn.p95, false, ms],
    ],
};

console.log('| Workload | Where | Measure | Baseline | Candidate | Ratio, median | Range |');
console.log('| --- | --- | --- | --- | --- | --- | --- |');
for (const workload of ['boot', 'TETRIS1', 'XONIX', 'debugger']) {
    for (const [kind, list] of Object.entries(measures)) {
        for (const [name, figure, more, text] of list) {
            const of = (side) =>
                runs
                    .filter((r) => r.side === side && r.kind === kind && r.figures.workload === workload)
                    .sort((a, b) => a.pair - b.pair)
                    .map((r) => figure(r.figures));
            const [b, c] = [of('baseline'), of('candidate')];
            if (b.every((v) => v === undefined)) continue;
            if (b.length !== Number(pairs) || c.length !== b.length || [...b, ...c].some((v) => !(v > 0))) {
                throw new Error(`${workload} ${kind} ${name}: not every pair has a figure`);
            }
            const ratios = b.map((v, i) => (more ? c[i] / v : v / c[i]));
            const range = `${Math.min(...ratios).toFixed(3)} to ${Math.max(...ratios).toFixed(3)}`;
            console.log(
                `| ${workload} | ${kind === 'keys' ? 'chromium' : kind} | ${name} | ${text(median(b))} | ` +
                    `${text(median(c))} | **${median(ratios).toFixed(3)}** | ${range} |`,
            );
        }
    }
}
