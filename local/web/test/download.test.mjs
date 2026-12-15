import assert from 'node:assert/strict';
import test from 'node:test';

import { download } from '../app/download.mjs';

test('each bundle is saved under its name', async () => {
    const saved = [];
    const revoked = [];
    const blobs = new Map();
    const urls = {
        createObjectURL(blob) {
            const url = `blob:${blobs.size}`;
            blobs.set(url, blob);
            return url;
        },
        revokeObjectURL: (url) => revoked.push(url),
    };
    const document = {
        createElement: () => ({
            click() {
                saved.push([this.download, this.href]);
            },
        }),
    };
    download({ name: 'a.tar', bytes: Uint8Array.of(1, 2) }, document, urls);
    download({ name: 'b.tar', bytes: Uint8Array.of(3) }, document, urls);
    assert.deepEqual(saved, [
        ['a.tar', 'blob:0'],
        ['b.tar', 'blob:1'],
    ]);
    assert.deepEqual([...new Uint8Array(await blobs.get('blob:0').arrayBuffer())], [1, 2]);
    assert.deepEqual(revoked, ['blob:0']);
});
