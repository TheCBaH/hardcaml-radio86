import assert from 'node:assert/strict';
import test from 'node:test';

import { keyUse } from '../app/keys.mjs';

const element = (tag) => ({ matches: (s) => s.split(', ').includes(tag) });
const [body, screen] = [element('body'), element('canvas')];
const use = (target, key, flags = {}) =>
    keyUse({ target, key, metaKey: false, ctrlKey: false, shiftKey: false, ...flags }, { body, screen });

test('the body and the screen are the machine', () => {
    for (const target of [body, screen]) {
        for (const key of ['a', ' ', 'Enter', 'Tab', 'F1', 'Shift', 'Control']) {
            assert.equal(use(target, key), 'machine', key);
        }
        assert.equal(use(target, 'c', { ctrlKey: true }), 'machine');
        assert.equal(use(target, 'A', { shiftKey: true }), 'machine');
    }
});

test('a control keeps its keys', () => {
    for (const tag of ['button', 'a', 'input', 'select', 'div']) {
        for (const key of ['a', ' ', 'Enter', 'Tab']) {
            assert.equal(use(element(tag), key), 'browser', `${tag} ${key}`);
        }
    }
});

test("the browser's keys", () => {
    for (const key of ['F11', 'F12']) assert.equal(use(screen, key), 'browser');
    assert.equal(use(screen, 'r', { metaKey: true }), 'browser');
    for (const key of ['R', 'I', 'Tab']) {
        assert.equal(use(screen, key, { ctrlKey: true, shiftKey: true }), 'browser', key);
    }
    // the modifiers themselves stay the machine's
    for (const key of ['Shift', 'Control']) {
        assert.equal(use(screen, key, { ctrlKey: true, shiftKey: true }), 'machine', key);
    }
});

test('Shift+Tab leaves the screen', () => {
    for (const target of [body, screen]) assert.equal(use(target, 'Tab', { shiftKey: true }), 'leave');
    assert.equal(use(element('button'), 'Tab', { shiftKey: true }), 'browser');
});
