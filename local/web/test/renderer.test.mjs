import assert from 'node:assert/strict';
import test from 'node:test';

import { Screen } from '../app/renderer.mjs';

// a canvas whose fillRect paints a bitmap, and whose fillText is noted
function canvas() {
    const pixels = new Map();
    const texts = [];
    const context = {
        fillStyle: '',
        fillRect(x, y, w, h) {
            for (let i = x; i < x + w; i++)
                for (let j = y; j < y + h; j++) pixels.set(`${i},${j}`, this.fillStyle);
        },
        fillText(text, x, y) {
            texts.push([text, x, y, this.fillStyle]);
        },
    };
    return { width: 0, height: 0, pixels, texts, getContext: () => context };
}

// the lines of a cell of a canvas at scale 1, # where the colour is not the background's
const picture = (c, column) =>
    Array.from({ length: 10 }, (_, line) =>
        Array.from({ length: 6 }, (_, dot) =>
            c.pixels.get(`${column * 6 + dot},${line}`) === '#000' ? '.' : '#',
        ).join(''),
    );

const rows = new Uint8Array(128 * 10);
rows[65 * 10 + 1] = 0b100001;
rows[65 * 10 + 8] = 0b111000;
const font = { width: 6, lines: 10, underline: 9, rows };
const frame = (codes, attrs) => ({
    rows: 1,
    columns: codes.length,
    codes: Uint8Array.from(codes),
    attrs: Uint8Array.from(attrs),
});
const glyph = ['......', '#....#', ...Array(6).fill('......'), '###...', '......'];
const empty = Array(10).fill('......');
const full = Array(10).fill('######');
const inverted = (p) => p.map((l) => [...l].map((d) => (d === '#' ? '.' : '#')).join(''));

test('the attributes of a font cell', () => {
    const c = canvas();
    const screen = new Screen(c, { scale: 1 });
    screen.glyphs(font);
    screen.frame(frame([65, 65, 65, 65, 65, 0xff], [0, 1, 2, 4, 5, 0]));
    assert.equal(c.width, 36);
    assert.equal(c.height, 10);
    assert.deepEqual(picture(c, 0), glyph);
    assert.deepEqual(picture(c, 1), empty);
    assert.deepEqual(picture(c, 2), inverted(glyph));
    assert.deepEqual(picture(c, 3), [...glyph.slice(0, 9), '######']);
    assert.deepEqual(picture(c, 4), [...empty.slice(0, 9), '######']);
    assert.deepEqual(picture(c, 5), empty);
    screen.frame(frame([0xff], [2]));
    assert.deepEqual(picture(c, 0), full);
});

test('only changed cells are drawn', () => {
    const screen = new Screen(canvas(), { scale: 2 });
    assert.equal(screen.frame(frame([65, 66], [0, 0])), 0, 'no atlas yet');
    screen.glyphs(font);
    assert.equal(screen.canvas.width, 24, 'the atlas draws the frame that waited');
    assert.equal(screen.frame(frame([65, 66], [0, 0])), 0);
    assert.equal(screen.frame(frame([65, 66], [0, 8])), 1);
    assert.equal(screen.frame(frame([66, 66], [0, 8])), 1);
    assert.equal(screen.frame(frame([66, 66, 66], [0, 8, 0])), 3, 'another layout');
});

test('without a font the characters are text', () => {
    const c = canvas();
    const screen = new Screen(c, { scale: 1 });
    screen.glyphs({ width: 6, lines: 10, underline: 9, chars: Array(128).fill(0x2598) });
    screen.frame(frame([1, 2], [0, 1]));
    assert.deepEqual(c.texts, [['▘', 0, 0, '#b8b8b8']]);
});
