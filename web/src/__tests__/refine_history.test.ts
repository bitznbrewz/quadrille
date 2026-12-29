import assert from 'node:assert/strict';
import { Session as InspectorSession } from 'node:inspector/promises';
import { test } from 'node:test';
import { setImmediate as tick } from 'node:timers/promises';
import { JSDOM } from 'jsdom';

test('only the selected refinement history survives switches and edits, and none survive lock', async t => {
  // Development React and mock call stacks themselves retain previous props.
  // Load production React in this test file's isolated Node process.
  process.env.NODE_ENV = 'production';
  const { window } = new JSDOM('<div id="root"></div>', { url: 'https://table.example.com/' });
  const { document } = window;
  Object.assign(globalThis, { window, document, HTMLElement: window.HTMLElement });
  const { createElement } = await import('react');
  const { createRoot } = await import('react-dom/client');
  const { flushSync } = await import('react-dom');
  const { RefineWorkbenchModal } = await import('../components/RefineWorkbenchModal');
  const root = createRoot(document.getElementById('root')!);
  const inspector = new InspectorSession();
  inspector.connect();
  t.after(() => { root.unmount(); inspector.disconnect(); window.close(); });

  const histories: WeakRef<object>[][] = [];
  function row(id: string) {
    return { id, deck_name: id, current_version: 0, target_bracket: ['Bracket_2'] };
  }
  function detail(id: string) {
    const revisions = [{ version: 0, deck_text: id, proposals: [] }];
    const session = { ...row(id), deck_name: id + histories.length, locked_cards: ['Forest'], revisions };
    histories.push([session, revisions, revisions[0], session.locked_cards].map(value => new WeakRef(value)));
    return session;
  }
  let denyWrite = false;
  let holdRead: (() => Promise<void>) | undefined;
  globalThis.fetch = async (url, init) => {
    const path = String(url);
    if (path.endsWith('/b') && holdRead) await holdRead();
    if (path.endsWith('/locked')) return new Response(null, { status: 401 });
    if (denyWrite && init?.method === 'POST') return new Response(null, { status: 403 });
    if (init?.method === 'DELETE') return Response.json({ deleted: 'a' });
    const res = new Response();
    res.json = async () => path.endsWith('?summary=1')
      ? { sessions: ['a', 'b', 'c', 'locked'].map(row), active_session: detail('a') }
      : detail(path.split('/')[4]);
    return res;
  };
  async function click(selector: string, ready: () => boolean) {
    flushSync(() => document.querySelector<HTMLElement>(selector)!.click());
    for (let i = 0; i < 100 && !ready(); i++) await tick();
    assert.ok(ready(), 'expected transition after ' + selector);
  }
  const showing = (title: string) => () =>
    document.querySelector('.refine-session-header h3')?.textContent === title;
  async function survivors() {
    await tick();
    await inspector.post('HeapProfiler.collectGarbage');
    return histories.map(refs => refs.some(ref => ref.deref() !== undefined));
  }

  flushSync(() => root.render(createElement(RefineWorkbenchModal, { presets: [], onClose: () => {} })));
  document.querySelector<HTMLInputElement>('#refine-token')!.value = 'a'.repeat(64);
  await click('button[type=submit]', showing('a0 v0'));
  await click('.refine-session-item:nth-child(2)', showing('b1 v0'));
  await click('.refine-del-btn', () => document.querySelectorAll('.refine-session-item').length === 3);
  // Stage reports update a history without changing its revision number.
  await click('.refine-stage-actions button', showing('b2 v0'));
  assert.deepEqual(await survivors(), [false, false, true]);
  await click('.refine-session-item:nth-child(2)', showing('c3 v0'));
  assert.deepEqual(await survivors(), [false, false, false, true]);
  await click('.refine-session-item:last-child', () => !!document.querySelector('#refine-token'));
  assert.deepEqual(await survivors(), [false, false, false, false]);

  // Unlike a detail read, a write starts with a private history still on screen.
  document.querySelector<HTMLInputElement>('#refine-token')!.value = 'b'.repeat(64);
  await click('button[type=submit]', showing('a4 v0'));
  denyWrite = true;
  await click('.refine-stage-actions button', () => !!document.querySelector('#refine-token'));
  assert.deepEqual(await survivors(), [false, false, false, false, false]);

  // A superseded read and an unfinished clipboard write can outlive the UI.
  document.querySelector<HTMLInputElement>('#refine-token')!.value = 'c'.repeat(64);
  await click('button[type=submit]', showing('a5 v0'));
  let resume!: () => void;
  holdRead = () => new Promise(resolve => { resume = resolve; });
  await click('.refine-session-item:nth-child(2)', () => !!resume);
  await click('.refine-session-item:nth-child(3)', showing('c6 v0'));
  let finishCopy!: () => void;
  const clipboard = { writeText: () => new Promise<void>(resolve => { finishCopy = resolve; }) };
  Object.defineProperty(globalThis, 'navigator', { configurable: true, value: { clipboard } });
  await click('.refine-header-actions button', () => !!finishCopy);
  await click('.refine-stage-actions button', () => !!document.querySelector('#refine-token'));
  assert.ok((await survivors()).every(alive => !alive));
  resume();
  finishCopy();
  await tick();
  assert.ok(document.querySelector('#refine-token'));
});
