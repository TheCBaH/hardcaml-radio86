// The screen on a canvas: the cells of the worker's frames, drawing only those that changed, with
// the glyphs of its glyphs message. A cell's attributes are blank, reverse, underline and
// highlight, bits 0 to 3; the CRTC's underline cursor is in the underline.
const BLANK = 1;
const REVERSE = 2;
const UNDERLINE = 4;
const HIGHLIGHT = 8;

const background = '#000';
const normal = '#b8b8b8';
const bright = '#fff';

export class Screen {
    constructor(canvas, { scale = 2 } = {}) {
        this.canvas = canvas;
        this.context = canvas.getContext('2d');
        this.scale = scale;
        this.atlas = null;
        this.last = null;
        // a key for each cell drawn
        this.shown = [];
        this.columns = 0;
    }

    // the atlas, and the last frame again with it
    glyphs(atlas) {
        this.atlas = atlas;
        this.shown = [];
        if (this.last) this.frame(this.last);
    }

    // the number of cells drawn
    frame(frame) {
        this.last = frame;
        const atlas = this.atlas;
        if (!atlas) return 0;
        const { rows, columns, codes, attrs } = frame;
        const width = columns * atlas.width * this.scale;
        const height = rows * atlas.lines * this.scale;
        if (this.canvas.width !== width || this.canvas.height !== height || columns !== this.columns) {
            // which also clears it
            this.canvas.width = width;
            this.canvas.height = height;
            this.columns = columns;
            this.shown = [];
        }
        let drawn = 0;
        for (let i = 0; i < rows * columns; i++) {
            const key = (codes[i] << 8) | attrs[i];
            if (this.shown[i] === key) continue;
            this.shown[i] = key;
            this.cell(Math.floor(i / columns), i % columns, codes[i], attrs[i]);
            drawn++;
        }
        return drawn;
    }

    cell(row, column, code, attr) {
        const { context, atlas, scale } = this;
        const w = atlas.width * scale;
        const h = atlas.lines * scale;
        const x = column * w;
        const y = row * h;
        const ink = attr & HIGHLIGHT ? bright : normal;
        const reverse = attr & REVERSE;
        const paper = reverse ? ink : background;
        const pen = reverse ? background : ink;
        context.fillStyle = paper;
        context.fillRect(x, y, w, h);
        context.fillStyle = pen;
        const shown = code < 128 && !(attr & BLANK);
        if (atlas.rows) {
            for (let line = 0; line < atlas.lines; line++) {
                let dots = shown ? atlas.rows[code * atlas.lines + line] : 0;
                if (attr & UNDERLINE && line === atlas.underline) dots = (1 << atlas.width) - 1;
                for (let dot = 0; dot < atlas.width; dot++) {
                    if (dots & (1 << (atlas.width - 1 - dot))) {
                        context.fillRect(x + dot * scale, y + line * scale, scale, scale);
                    }
                }
            }
        } else {
            if (shown) {
                context.font = `${(atlas.lines - 1) * scale}px monospace`;
                context.textBaseline = 'top';
                context.fillText(String.fromCodePoint(atlas.chars[code]), x, y, w);
            }
            if (attr & UNDERLINE) context.fillRect(x, y + atlas.underline * scale, w, scale);
        }
    }
}
