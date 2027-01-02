// The rounds of a worker's console by the way they went, { general, live }, and whether that is the expected one.
export const wrongPath = 3;

export class PathError extends Error {}

export function checkPath(expected, rounds) {
    if (!expected) return;
    if (!['general', 'live'].includes(expected)) throw new Error(`no path ${expected}`);
    const counts = `${rounds.general} general rounds, ${rounds.live} live`;
    console.log(counts);
    const other = expected === 'live' ? 'general' : 'live';
    if (rounds[expected] === 0 && rounds[other] === 0) throw new Error('no rounds');
    if (rounds[expected] === 0 || rounds[other] !== 0) {
        throw new PathError(`${counts}: not the expected ${expected} path`);
    }
}
