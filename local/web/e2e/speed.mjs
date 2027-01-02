// The clocks a second of the site's page at full speed.
// usage: node speed.mjs [--expect general|live] <site directory> <workload, or debugger> <output>
//   --expect is the path of its console rounds: exits with 3 when they took the other.
import { writeFileSync } from 'node:fs';
import { parseArgs } from 'node:util';

import { PathError, checkPath, wrongPath } from '../test/path.mjs';
import { openSite, rounds } from './page.mjs';

const { values: options, positionals } = parseArgs({
    options: { expect: { type: 'string' } },
    allowPositionals: true,
});
const [site, workload, output] = positionals;
const { open, problems, close } = await openSite(site);
try {
    const page = await open('');
    await page.evaluate(() => import('/web/e2e/speed_page.mjs'));
    page.setDefaultTimeout(600_000);
    const rate = Math.round(await page.evaluate((w) => window.rk86Speed(w), workload));
    if (options.expect) checkPath(options.expect, await rounds(page));
    if (problems.length > 0) throw new Error(problems.join('\n'));
    writeFileSync(output, `${JSON.stringify({ workload, rate })}\n`);
    console.log(`speed ${workload}: ${(rate / 1e6).toFixed(2)} M clocks a second`);
} catch (e) {
    console.error(`speed ${workload}: ${e.message}`);
    process.exitCode = e instanceof PathError ? wrongPath : 1;
} finally {
    await close();
}
