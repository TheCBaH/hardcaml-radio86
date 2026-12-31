// Whose a key event of the page is: pure, for the page and its tests.

// 'machine', 'leave' (the screen gives up the focus) or 'browser'. The machine's are the events of the
// body and the screen: buttons, links, inputs and selects keep their keys.
export function keyUse(e, { body, screen }) {
    if (e.metaKey || e.key === 'F11' || e.key === 'F12') return 'browser';
    if (e.target !== body && e.target !== screen) return 'browser';
    // Ctrl with a letter is the monitor's control character; with Shift too it is the browser's
    if (e.ctrlKey && e.shiftKey && e.key !== 'Shift' && e.key !== 'Control') return 'browser';
    return e.key === 'Tab' && e.shiftKey ? 'leave' : 'machine';
}
