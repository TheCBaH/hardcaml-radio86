// The files a program and its imports load, and their size as they are and compressed one by one, as
// a static server sends them.
// usage: node bundle-size.mjs <name> <entry>
import { readFileSync } from 'node:fs';
import { createRequire } from 'node:module';
import { resolve } from 'node:path';
import { gzipSync } from 'node:zlib';

const [name, entry] = process.argv.slice(2);
const files = new Set([resolve(entry)]);
let bytes = 0;
let compressed = 0;
let bare = 0;
for (const file of files) {
    const text = readFileSync(file);
    bytes += text.length;
    compressed += gzipSync(text, { level: 9 }).length;
    const imports = /^import\s+(?:[^"';]*\sfrom\s+)?["']([^"']+)["']/gm;
    for (const [, path] of text.toString().matchAll(imports)) {
        if (path.startsWith('node:')) continue;
        // a browser resolves only relative paths: the others need a bundler or a rewrite
        if (!path.startsWith('.')) bare++;
        files.add(createRequire(file).resolve(path));
    }
}
console.log(
    `${name}: ${files.size} files, ${bytes} bytes, ${compressed} gzipped, ${bare} imports by package name`,
);
