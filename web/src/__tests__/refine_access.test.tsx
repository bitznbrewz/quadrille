import assert from 'node:assert/strict';
import { test } from 'node:test';
import { JSDOM } from 'jsdom';
import { act } from 'react';
import { RefineWorkbenchModal } from '../components/RefineWorkbenchModal';

test('the workbench sends only an in-memory owner token and locks on denial or close', async () => {
  const { window } = new JSDOM('<div id="root"></div>', { url: 'https://table.example.com/?room=test' });
  const { document } = window;
  const token = 'a'.repeat(64);
  const requests: { url: string; init: RequestInit }[] = [];
  window.localStorage.setItem('quadrille-table:token:test', 'game-seat');
  Object.assign(globalThis, {
    window, document, HTMLElement: window.HTMLElement, IS_REACT_ACT_ENVIRONMENT: true,
    fetch: async (url: string, init: RequestInit) => {
      requests.push({ url, init });
      if (new Headers(init.headers).get('Authorization') !== `Bearer ${token}` ||
          init.method === 'DELETE') {
        return Response.json({ error: 'untrusted response text' }, { status: 401 });
      }
      return Response.json({ sessions: [{
        id: 'test', deck_name: 'Private deck', current_version: 0,
        target_bracket: ['Bracket_2'], revisions: [],
      }] });
    },
  });
  const { createRoot } = await import('react-dom/client');
  const root = createRoot(document.getElementById('root')!);
  const show = () => root.render(<RefineWorkbenchModal presets={[]} onClose={() => root.render(null)} />);
  const unlock = async (value: string) => {
    const input = document.querySelector('input[type=password]') as HTMLInputElement;
    assert.equal(input.autocomplete, 'off');
    input.value = value;
    await act(async () => { document.querySelector<HTMLButtonElement>('button[type=submit]')!.click(); });
    assert.equal(input.value, '');
  };
  try {
    act(show);
    assert.equal(requests.length, 0);
    await unlock('b'.repeat(64));
    assert.match(document.body.textContent!, /rejected the owner token/);
    assert.doesNotMatch(document.body.textContent!, /untrusted response text|Private deck/);
    await unlock(token);
    assert.match(document.body.textContent!, /Private deck/);
    assert.equal(document.querySelector('input[type=password]'), null);
    await act(async () => { document.querySelector<HTMLButtonElement>('.refine-del-btn')!.click(); });
    assert.doesNotMatch(document.body.textContent!, /Private deck/);
    await unlock(token);
    assert.deepEqual(requests.map(({ url, init }) => [url, init.method ?? 'GET']), [
      ['/api/refine/sessions', 'GET'],
      ['/api/refine/sessions', 'GET'],
      ['/api/refine/sessions/test', 'DELETE'],
      ['/api/refine/sessions', 'GET'],
    ]);
    for (const { init } of requests.slice(1)) {
      assert.equal(new Headers(init.headers).get('Authorization'), `Bearer ${token}`);
      assert.equal(init.mode, 'same-origin');
      assert.equal(init.redirect, 'error');
      assert.equal(init.cache, 'no-store');
      assert.equal(init.credentials, 'same-origin');
    }
    act(() => document.querySelector<HTMLButtonElement>('[aria-label="Close and lock workbench"]')!.click());
    assert.ok(requests.at(-1)!.init.signal!.aborted);
    act(show);
    assert.ok(document.querySelector('input[type=password]'));
    assert.equal(requests.length, 4);
    assert.equal(window.localStorage.length, 1);
    assert.equal(window.localStorage.getItem('quadrille-table:token:test'), 'game-seat');
    assert.equal(window.sessionStorage.length, 0);
    assert.equal(document.cookie, '');
    assert.ok(!document.body.innerHTML.includes(token));

    act(() => root.render(null));
    const insecure = new JSDOM('', { url: 'http://table.example.com/' });
    Object.assign(globalThis, { window: insecure.window });
    act(show);
    assert.match(document.body.textContent!, /HTTPS or on localhost/);
    assert.equal(document.querySelector('input'), null);
    assert.equal(requests.length, 4);
    insecure.window.close();
  } finally {
    act(() => root.unmount());
    window.close();
  }
});
