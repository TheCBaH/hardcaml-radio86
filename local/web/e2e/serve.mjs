// The files of directories, each under its prefix, as GitHub Pages serves a project's site.
import { readFile } from 'node:fs/promises';
import { createServer } from 'node:http';
import { extname, join, normalize } from 'node:path';

const types = {
    '.html': 'text/html; charset=utf-8',
    '.css': 'text/css',
    '.js': 'text/javascript',
    '.mjs': 'text/javascript',
    '.wasm': 'application/wasm',
};

export function serve(roots) {
    const server = createServer(async (request, response) => {
        const path = new URL(request.url, 'http://localhost').pathname;
        try {
            const prefix = Object.keys(roots).find((p) => path.startsWith(p));
            if (!prefix) throw new Error('outside');
            const root = roots[prefix];
            const name = normalize(path.slice(prefix.length) || 'index.html');
            if (name.startsWith('..')) throw new Error('outside');
            const body = await readFile(join(root, name));
            const type = types[extname(name)] ?? 'application/octet-stream';
            response.writeHead(200, { 'content-type': type });
            response.end(body);
        } catch {
            response.writeHead(404);
            response.end();
        }
    });
    return new Promise((done) => server.listen(0, '127.0.0.1', () => done(server)));
}
