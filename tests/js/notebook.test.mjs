// tests/js/notebook.test.mjs --- Unit tests for the DOM-free parts of
// assets/notebook.js (GitHub issue #47). Run with `make test-js`
// (node --test tests/js/).
//
// SPDX-License-Identifier: MIT

import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import vm from 'node:vm';

// Load notebook.js into a sandbox. It only touches the DOM inside functions,
// apart from one window listener (beforeunload), which we record.
function loadNotebook() {
  const listeners = {};
  const sandbox = {
    window: { addEventListener: (t, f) => { listeners[t] = f; } },
    btoa: (s) => Buffer.from(s, 'binary').toString('base64'),
    setTimeout, clearTimeout, console,
  };
  vm.createContext(sandbox);
  const src = readFileSync(new URL('../../assets/notebook.js', import.meta.url), 'utf8');
  vm.runInContext(src + `
    ;globalThis.NbSaveTracker = NbSaveTracker;
    globalThis.nbPreviewAllows = nbPreviewAllows;
    globalThis.nbPreviewRenders = nbPreviewRenders;
    globalThis.nbSafeHref = nbSafeHref;
    globalThis.nbSymbolRegExp = nbSymbolRegExp;
    globalThis.nbMarkdownInline = nbMarkdownInline;
    globalThis.nbOutputsForSave = nbOutputsForSave;
    globalThis.nbArrayBufferToBase64 = nbArrayBufferToBase64;
    globalThis.setNbPanel = (p) => { nbPanel = p; };`, sandbox);
  return { nb: sandbox, listeners };
}

// A tracker driven by a fake clock, recording what it sends. Its reply
// timeout is never fired by fire(); one test below covers it on its own.
const NO_REPLY_MS = 999999;
function makeTracker(nb, opts = {}) {
  const sent = [];
  const timers = new Map();
  let seq = 0;
  const t = new nb.NbSaveTracker({
    send: (id) => sent.push(id),
    canSave: opts.canSave || (() => true),
    schedule: (fn, ms) => { const id = ++seq; timers.set(id, { fn, ms }); return id; },
    cancel: (id) => timers.delete(id),
    replyTimeoutMs: NO_REPLY_MS,
  });
  const fire = () => {             // run every pending timer once, except reply timeouts
    const pending = [...timers.entries()].filter(([, t]) => t.ms !== NO_REPLY_MS);
    for (const [id] of pending) timers.delete(id);
    for (const [, { fn }] of pending) fn();
  };
  const saveTimers = () => new Map([...timers].filter(([, t]) => t.ms !== NO_REPLY_MS));
  // A live view of the pending save/retry timers (reply timeouts left out).
  const view = { get size() { return saveTimers().size; }, values: () => saveTimers().values() };
  return { t, sent, timers: view, fire };
}

const { nb, listeners } = loadNotebook();

test('an edit schedules a debounced save about 2 s later', () => {
  const { t, sent, timers, fire } = makeTracker(nb);
  t.markDirty();
  t.markDirty();
  assert.equal(timers.size, 1, 'one pending save, not one per edit');
  assert.equal([...timers.values()][0].ms, 2000);
  assert.equal(sent.length, 0);
  fire();
  assert.deepEqual(sent, [1]);
  assert.equal(t.state(), 'saving');
});

test('the notebook stays dirty until the backend confirms the save', () => {
  const { t, fire } = makeTracker(nb);
  t.markDirty(); fire();
  assert.equal(t.dirty, true);
  assert.equal(t.busy(), true);
  t.onSaved(1);
  assert.equal(t.dirty, false);
  assert.equal(t.state(), 'saved');
  assert.equal(t.busy(), false);
});

test('a reply for another save id is ignored', () => {
  const { t, fire } = makeTracker(nb);
  t.markDirty(); fire();
  t.onSaved(99);
  assert.equal(t.state(), 'saving');
  t.onError(98, 'nope');
  assert.equal(t.state(), 'saving');
});

test('an edit made while a save is in flight keeps the notebook dirty and saves again', () => {
  const { t, sent, fire } = makeTracker(nb);
  t.markDirty(); fire();               // save 1 in flight
  t.markDirty();                       // edit during the save
  fire();                              // debounce fires, but save 1 is still in flight
  assert.deepEqual(sent, [1], 'never two saves at once');
  t.onSaved(1);
  assert.equal(t.dirty, true, 'save 1 did not include the later edit');
  fire();
  assert.deepEqual(sent, [1, 2]);
  t.onSaved(2);
  assert.equal(t.dirty, false);
});

test('a failed save stays dirty, reports the error and retries with backoff', () => {
  const { t, sent, timers, fire } = makeTracker(nb);
  t.markDirty(); fire();
  t.onError(1, 'disk full');
  assert.equal(t.dirty, true);
  assert.equal(t.state(), 'error');
  assert.equal(t.error, 'disk full');
  assert.equal([...timers.values()][0].ms, 2000);
  fire();                              // retry 1
  assert.deepEqual(sent, [1, 2]);
  t.onError(2, 'disk full');
  assert.equal([...timers.values()][0].ms, 4000, 'backoff doubles');
  t.markDirty();                       // an edit does not cut the backoff short
  assert.equal([...timers.values()][0].ms, 4000);
  fire();
  t.onSaved(3);
  assert.equal(t.state(), 'saved');
  assert.equal(t.error, null);
  assert.equal(t.backoffMs, 0);
});

test('a save that gets no reply in time counts as failed and is retried', () => {
  const sent = [];
  const timers = new Map();
  let seq = 0;
  const t = new nb.NbSaveTracker({
    send: (id) => sent.push(id),
    schedule: (fn, ms) => { const id = ++seq; timers.set(id, { fn, ms }); return id; },
    cancel: (id) => timers.delete(id),
    replyTimeoutMs: 30000,
  });
  const fire = (ms) => {
    for (const [id, tm] of [...timers.entries()]) if (tm.ms === ms) { timers.delete(id); tm.fn(); }
  };
  t.markDirty();
  fire(2000);                          // debounce -> save 1 sent
  assert.deepEqual(sent, [1]);
  assert.ok([...timers.values()].some(tm => tm.ms === 30000), 'a reply timeout is armed');
  fire(30000);                         // no reply arrives
  assert.equal(t.state(), 'error');
  assert.match(t.error, /no reply/i);
  fire(2000);                          // backoff retry
  assert.deepEqual(sent, [1, 2]);
  t.onSaved(1);                        // a late reply to the abandoned save is ignored
  assert.equal(t.state(), 'saving');
  t.onSaved(2);
  assert.equal(t.state(), 'saved');
  assert.ok(![...timers.values()].some(tm => tm.ms === 30000), 'the timeout is cleared by the reply');
});

test('backoff is capped', () => {
  const { t, timers, fire } = makeTracker(nb);
  t.markDirty();
  for (let i = 1; i <= 10; i++) { fire(); t.onError(i, 'x'); }
  assert.equal([...timers.values()][0].ms, 60000);
});

test('nothing is sent while the notebook cannot save (no path, or a preview)', () => {
  let can = false;
  const { t, sent, fire } = makeTracker(nb, { canSave: () => can });
  t.markDirty(); fire();
  assert.deepEqual(sent, []);
  assert.equal(t.state(), 'unsaved');
  can = true;
  t.markDirty(); fire();
  assert.deepEqual(sent, [1]);
});

test('beforeunload warns only while there is unsaved work', () => {
  const handler = listeners.beforeunload;
  assert.equal(typeof handler, 'function');
  const { t, fire } = makeTracker(nb);
  nb.setNbPanel({ _saves: t });
  const ev = () => { const e = { prevented: false, preventDefault() { this.prevented = true; } }; handler(e); return e; };
  assert.equal(ev().prevented, false);
  t.markDirty();
  assert.equal(ev().prevented, true);
  fire();
  assert.equal(ev().prevented, true, 'still warns while the save is in flight');
  t.onSaved(1);
  assert.equal(ev().prevented, false);
  nb.setNbPanel(null);
});

test('a preview never sends messages that run code', () => {
  for (const type of ['run-cell', 'widget-set', 'notebook-restart'])
    assert.equal(nb.nbPreviewAllows(type, true), false, type);
  assert.equal(nb.nbPreviewAllows('save-notebook', true), true);
  assert.equal(nb.nbPreviewAllows('run-cell', false), true);
});

test('a preview renders only outputs that cannot run script', () => {
  for (const kind of ['value', 'stdout', 'error', 'markdown', 'table', 'hash-table', 'arrow', 'omitted'])
    assert.equal(nb.nbPreviewRenders({ kind, payload: 'x' }), true, kind);
  for (const kind of ['html', 'svg', 'mermaid', 'vega-lite', 'widget'])
    assert.equal(nb.nbPreviewRenders({ kind, payload: 'x' }), false, kind);
  assert.equal(nb.nbPreviewRenders({ kind: 'image', payload: 'data:image/png;base64,AA' }), true);
  assert.equal(nb.nbPreviewRenders({ kind: 'image', payload: 'https://tracker.example/p.png' }), false);
});

test('markdown links cannot inject script or attributes', () => {
  assert.equal(nb.nbSafeHref('javascript:alert(1)'), '#');
  assert.equal(nb.nbSafeHref(' JavaScript:alert(1)'), '#');
  assert.equal(nb.nbSafeHref('data:text/html,x'), '#');
  assert.equal(nb.nbSafeHref('https://ok.example/a?b=1&c=2'), 'https://ok.example/a?b=1&amp;c=2');
  const html = nb.nbMarkdownInline('[x](" onmouseover="alert(1))');
  assert.ok(!/onmouseover="/.test(html), html);
});

test('very large outputs are replaced before sending a save', () => {
  const big = { kind: 'value', payload: 'a'.repeat(9 * 1024 * 1024) };
  const small = { kind: 'value', payload: 'ok' };
  const out = nb.nbOutputsForSave([big, small]);
  assert.equal(out[0].kind, 'omitted');
  assert.deepEqual(out[1], small);
});

test('base64 of a large buffer matches Node', () => {
  const buf = new Uint8Array(200000).map((_, i) => i % 256);
  assert.equal(nb.nbArrayBufferToBase64(buf.buffer), Buffer.from(buf).toString('base64'));
});

test('nbSymbolRegExp matches whole Lisp symbols, earmuffs included', () => {
  const { nb } = loadNotebook();
  const re = (sym) => nb.nbSymbolRegExp(sym);
  assert.ok(re('*SIGMA*').test('(lorenz *sigma* *rho*)'));
  assert.ok(re('*SIGMA*').test("(symbol-value '*sigma*)"));
  assert.ok(re('N').test('(* n 2)'));
  assert.ok(re('N').test('n'));
  assert.ok(!re('N').test('(print name)'));
  assert.ok(!re('*SIGMA*').test('(print *sigma*-old)'));
  assert.ok(!re('RATE').test('(print *rate*)'));
});
