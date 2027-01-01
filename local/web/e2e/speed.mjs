// The clocks a second of the site's page at full speed.
// usage: node speed.mjs <site directory> <workload, or debugger> <output>
import { writeFileSync } from 'node:fs';

import { openSite } from './page.mjs';

const [site, workload, output] = process.argv.slice(2);
const { open, problems, close } = await openSite(site);
try {
    const page = await open('');
    await page.evaluate(() => import('/web/e2e/speed_page.mjs'));
    page.setDefaultTimeout(600_000);
    const rate = Math.round(await page.evaluate((w) => window.rk86Speed(w), workload));
    if (problems.length > 0) throw new Error(problems.join('\n'));
    writeFileSync(output, `${JSON.stringify({ workload, rate })}\n`);
    console.log(`speed ${workload}: ${(rate / 1e6).toFixed(2)} M clocks a second`);
} catch (e) {
    console.error(`speed ${workload}: ${e.message}`);
    process.exitCode = 1;
} finally {
    await close();
}
