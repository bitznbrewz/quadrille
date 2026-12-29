import assert from 'node:assert/strict';
import { test, type TestContext } from 'node:test';
import { JSDOM } from 'jsdom';
import { act } from 'react';
import { RefineWorkbenchModal } from '../components/RefineWorkbenchModal';
import { mountTable } from './mountTable';
import { OCAML_SERVER_MSG_FIXTURES } from './ocaml_wire_fixtures.generated';

const api = '/api/refine/sessions';
const list = api + '?summary=1';

function row(id: string, current_version = 0) {
  return { id, deck_name: `Deck ${id}`, current_version, target_bracket: ['Bracket_2'] };
}

function session(id: string, version = 0) {
  return {
    ...row(id, version), locked_cards: [`Locked ${id}`], engine: ['Cr_engine'],
    revisions: Array.from({ length: version + 1 }, (_, v) => ({
      version: v, deck_text: `Decklist ${id}-${v}`, note: `Revision ${v}`, proposals: [],
    })),
  };
}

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
      // A legacy server ignores the query and returns full details inline.
      const detail = { ...session('test'), deck_name: 'Private deck' };
      return Response.json(url === list ? { sessions: [detail] } : detail);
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
      [list, 'GET'],
      [list, 'GET'],
      ['/api/refine/sessions/test', 'GET'],
      ['/api/refine/sessions/test', 'DELETE'],
      [list, 'GET'],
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
    assert.equal(requests.length, 5);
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
    assert.equal(requests.length, 5);
    insecure.window.close();
  } finally {
    act(() => root.unmount());
    window.close();
  }
});

// Deliberately let aborted fetches resolve, so the tests also exercise replies
// already in flight when the user switches sessions, closes or changes owner.
function workbench(t: TestContext, document: Document) {
  const pending: {
    url: string; init: RequestInit;
    resolve: (resp: Response) => void; reject: (reason: Error) => void;
  }[] = [];
  t.mock.method(globalThis, 'fetch', (url: string, init: RequestInit) =>
    new Promise<Response>((resolve, reject) => pending.push({ url, init, resolve, reject })));
  const idle = () => assert.deepEqual(pending.map(p => p.url), []);
  t.after(idle);
  function take(url: string, method = 'GET', owner = 'a') {
    const next = pending.shift();
    assert.ok(next, 'Expected request for ' + url);
    assert.equal(next.url, url);
    assert.equal(next.init.method ?? 'GET', method);
    const headers = new Headers(next.init.headers);
    assert.equal(headers.get('Authorization'), 'Bearer ' + owner.repeat(64));
    assert.equal(headers.has('Origin'), false);
    assert.equal(headers.has('Referer'), false);
    assert.equal(next.init.mode, 'same-origin');
    assert.equal(next.init.credentials, 'same-origin');
    assert.equal(next.init.redirect, 'error');
    assert.equal(next.init.referrerPolicy, method === 'GET' ? 'no-referrer' : 'origin');
    assert.equal(next.init.cache, 'no-store');
    return {
      signal: next.init.signal!,
      body: next.init.body,
      reply: (data: unknown, status = 200) =>
        act(async () => next.resolve(Response.json(data, { status }))),
      drop: () => act(async () => next.reject(new TypeError('Connection dropped'))),
    };
  }
  const element = (selector: string) => {
    const el = document.querySelector<HTMLElement>(selector);
    assert.ok(el, 'Missing ' + selector);
    return el;
  };
  const click = (selector: string) => act(() => element(selector).click());
  const item = (id: string) => {
    const el = Array.from(document.querySelectorAll<HTMLElement>('.refine-session-item'))
      .find(el => el.querySelector('.refine-session-title span')?.textContent === 'Deck ' + id);
    assert.ok(el, 'Missing deck ' + id);
    return el;
  };
  function unlock(owner = 'a') {
    document.querySelector<HTMLInputElement>('#refine-token')!.value = owner.repeat(64);
    click('button[type=submit]');
    return take(list, 'GET', owner);
  }
  return {
    document, idle, take, unlock, click, item, element,
    select: (id: string) => act(() => item(id).click()),
    remove: (id: string) => act(() => item(id).querySelector<HTMLButtonElement>('.refine-del-btn')!.click()),
    header: () => element('.refine-session-header h3').textContent,
  };
}

async function mountWorkbench(t: TestContext) {
  const { window } = new JSDOM('<div id="root"></div>', { url: 'https://table.example.com/' });
  const { document } = window;
  Object.assign(globalThis, { window, document, HTMLElement: window.HTMLElement, IS_REACT_ACT_ENVIRONMENT: true });
  const { createRoot } = await import('react-dom/client');
  const root = createRoot(document.getElementById('root')!);
  const presets = [{ id: 'preset', name: 'Preset', commander: 'Commander', source_label: 'Test' }];
  act(() => root.render(<RefineWorkbenchModal presets={presets} onClose={() => root.render(null)} />));
  t.after(() => { act(() => root.unmount()); window.close(); });
  return workbench(t, document);
}

for (const shape of ['summary', 'legacy']) {
  test(`${shape} listings skip invalid and duplicate IDs without hiding the first usable deck`, async t => {
    const w = await mountWorkbench(t);
    const rows = [
      null, session(''), session(' a '), session('a.b'), session('b'.repeat(81)),
      { ...session('broken'), revisions: [] }, { ...session('missing'), target_bracket: null },
      session('copy'), { ...session('copy'), deck_name: 'Backup' }, session('A_1-2'),
    ];
    await w.unlock().reply(shape === 'legacy'
      ? { sessions: [row('no-history'), ...rows] }
      : { sessions: [...rows.slice(0, -1), row('A_1-2')], active_session: session('copy') });
    if (shape === 'summary') {
      assert.equal(w.document.querySelector('.refine-session-header'), null);
      await w.take(api + '/A_1-2').reply(session('A_1-2'));
    }
    assert.equal(w.header(), 'Deck A_1-2 v0');
    assert.equal(w.document.querySelectorAll('.refine-session-item').length, 1);
    assert.equal(w.document.querySelectorAll('.refine-del-btn').length, 1);
    assert.doesNotMatch(w.document.body.textContent!, /Backup|Deck copy/);
  });
}

test('a legacy server must resolve the expected ID before an edit or inactive deletion', async t => {
  const w = await mountWorkbench(t);
  await w.unlock().reply({ sessions: [session('a'), session('b')] });
  w.click('.refine-stage-actions button');
  await w.take(api + '/a').reply(session('b'));
  w.idle();
  assert.match(w.element('.refine-banner.is-error').textContent!, /Invalid session detail/);
  w.remove('b');
  await w.take(api + '/b').reply(session('a'));
  w.idle();
  assert.equal(w.header(), 'Deck a v0');
  w.remove('b');
  await w.take(api + '/b').reply({ error: 'Missing' }, 404);
  w.idle();
  assert.match(w.element('.refine-banner.is-error').textContent!, /Missing/);
  w.click('.refine-stage-actions button');
  await w.take(api + '/a').reply(session('a'));
  await w.take(api + '/a/run', 'POST').reply(session('b', 1));
  assert.match(w.element('.refine-banner.is-error').textContent!, /Invalid session detail/);
  assert.equal(w.header(), 'Deck a v0');
  w.remove('b');
  await w.take(api + '/b').reply(session('b'));
  await w.take(api + '/b', 'DELETE').reply({ deleted: 'a' });
  assert.match(w.element('.refine-banner.is-error').textContent!, /Invalid deletion response/);
  assert.equal(w.document.querySelectorAll('.refine-session-item').length, 2);
});

test('the session button changes decks without carrying a late clipboard notice along', async t => {
  const w = await mountWorkbench(t);
  const original = Object.getOwnPropertyDescriptor(globalThis, 'navigator');
  t.after(() => {
    if (original) Object.defineProperty(globalThis, 'navigator', original);
    else Reflect.deleteProperty(globalThis, 'navigator');
  });
  let finish!: () => void;
  let fail!: () => void;
  const clipboard = { writeText: () => new Promise<void>((resolve, reject) => {
    finish = resolve;
    fail = () => reject(new Error('Clipboard denied'));
  }) };
  Object.defineProperty(globalThis, 'navigator', { configurable: true, value: { clipboard } });
  await w.unlock().reply({ sessions: [row('a'), row('b')], active_session: session('a') });
  w.click('.refine-header-actions button');
  const select = w.item('b').querySelector<HTMLButtonElement>('button.refine-session-title')!;
  select.focus();
  assert.equal(w.document.activeElement, select);
  act(() => select.click());
  await w.take(api + '/b').reply(session('b', 1));
  assert.equal(select.getAttribute('aria-current'), 'true');
  await act(async () => finish());
  assert.equal(w.document.querySelector('.refine-banner.is-info')?.textContent, undefined);
  w.click('.refine-header-actions button');
  await act(async () => finish());
  assert.match(w.element('.refine-banner.is-info').textContent!, /Copied v1/);

  // The clipboard may settle before the deletion response changes selection.
  w.click('.refine-header-actions button');
  w.remove('b');
  await act(async () => finish());
  await w.take(api + '/b', 'DELETE').reply({ deleted: 'b' });
  await w.take(api + '/a').reply(session('a'));
  assert.equal(w.document.querySelector('.refine-banner.is-info')?.textContent, undefined);
  w.click('.refine-header-actions button');
  w.remove('a');
  await act(async () => fail());
  await w.take(api + '/a', 'DELETE').reply({ deleted: 'a' });
  assert.ok(w.element('.refine-new-form'));
  assert.equal(w.document.querySelector('.refine-banner.is-error')?.textContent, undefined);
});

test('only the latest selection can show details, including after a disconnect or wrong ID', async t => {
  const w = await mountWorkbench(t);
  await w.unlock().reply({
    sessions: [row('a'), row('b'), row('c')], active_session: session('a'), sparky_default_model: 'Test model',
  });
  assert.match(w.element('.refine-subtitle').textContent!, /Test model/);
  assert.equal(w.header(), 'Deck a v0');
  w.idle();
  w.select('b');
  const oldB = w.take(api + '/b');
  assert.match(w.element('[role=status]').textContent!, /Loading session b/);
  assert.equal(w.document.querySelector('.refine-session-header, .refine-new-form'), null);
  w.select('c');
  const oldC = w.take(api + '/c');
  w.select('b');
  assert.ok(oldB.signal.aborted && oldC.signal.aborted);
  await w.take(api + '/b').reply(session('b', 2));
  await oldB.reply(session('b', 1));
  await oldC.drop();
  assert.equal(w.header(), 'Deck b v2');
  assert.match(w.item('b').textContent!, /v2/);
  assert.equal(w.document.querySelector('[role=alert]'), null);
  w.select('a');
  await w.take(api + '/a').drop();
  assert.match(w.element('[role=alert]').textContent!, /Connection dropped/);
  w.click('[role=alert] button');
  await w.take(api + '/a').reply(session('c'));
  assert.match(w.element('[role=alert]').textContent!, /Invalid session detail/);
  assert.equal(w.document.querySelector('.refine-session-header'), null);
  w.click('[role=alert] button');
  await w.take(api + '/a').reply({ ...session('a'), revisions: [] });
  assert.match(w.element('[role=alert]').textContent!, /Invalid session detail/);
  w.select('a');
  await w.take(api + '/a').reply(session('a', 3));
  assert.equal(w.header(), 'Deck a v3');
  assert.match(w.element('.refine-history-block').textContent!, /4 versions/);
});

test('deleting an inactive row preserves selection, deleting the active row loads its successor', async t => {
  const w = await mountWorkbench(t);
  await w.unlock().reply({ sessions: [row('a'), row('b'), row('c')], active_session: session('a') });
  w.remove('c');
  const first = w.take(api + '/c', 'DELETE');
  w.select('b');
  assert.equal(w.header(), 'Deck a v0');
  assert.ok(w.element('.refine-sidebar .primary').matches(':disabled'));
  await first.reply({ error: 'Busy' }, 409);
  assert.match(w.element('.refine-banner.is-error').textContent!, /Busy/);
  w.remove('c');
  await w.take(api + '/c', 'DELETE').reply({ deleted: 'c' });
  assert.equal(w.header(), 'Deck a v0');
  w.idle();
  w.select('b');
  const old = w.take(api + '/b');
  w.remove('b');
  assert.ok(old.signal.aborted);
  await w.take(api + '/b', 'DELETE').reply({ deleted: 'b' });
  await w.take(api + '/a').reply(session('a', 2));
  await old.reply(session('b'));
  assert.equal(w.header(), 'Deck a v2');
  assert.equal(w.document.querySelectorAll('.refine-session-item').length, 1);
  w.remove('a');
  await w.take(api + '/a', 'DELETE').reply({ deleted: 'a' });
  assert.equal(w.document.querySelector('.refine-session-item'), null);
  assert.ok(w.element('.refine-new-form'));
});

test('create, config and apply use the returned session and update the sidebar without a second read', async t => {
  const w = await mountWorkbench(t);
  await w.unlock().drop();
  assert.match(w.element('[role=alert]').textContent!, /Connection dropped/);
  await w.unlock().reply({ sessions: [], active_session: null });
  w.click('.refine-new-form button.primary');
  const create = w.take(api, 'POST');
  assert.equal(JSON.parse(String(create.body)).preset_id, 'preset');
  await create.reply(session('new'), 201);
  assert.equal(w.header(), 'Deck new v0');
  const bracket = w.element('.refine-header-controls select') as HTMLSelectElement;
  act(() => {
    bracket.value = '4';
    bracket.dispatchEvent(new w.document.defaultView!.Event('change', { bubbles: true }));
  });
  const config = w.take(api + '/new/config', 'POST');
  assert.deepEqual(JSON.parse(String(config.body)), { target_bracket: 4 });
  assert.ok(bracket.disabled);
  const edited = { ...session('new'), target_bracket: ['Bracket_4'] };
  const proposal = { id: 'swap', cut: 'Forest', add: 'Mountain' };
  await config.reply({ ...edited, revisions: [{ ...edited.revisions[0], proposals: [proposal] }] });
  assert.match(w.item('new').textContent!, /B4/);
  w.click('.refine-proposals-header button.primary');
  const apply = w.take(api + '/new/apply', 'POST');
  assert.deepEqual(JSON.parse(String(apply.body)), { proposal_ids: ['swap'] });
  await apply.reply({ ...session('new', 1), target_bracket: edited.target_bracket });
  assert.equal(w.header(), 'Deck new v1');
  assert.match(w.item('new').textContent!, /B4v1/);
});

test('Propose Swaps makes one same-origin write and locks on a 403', async t => {
  const w = await mountWorkbench(t);
  await w.unlock().reply({ sessions: [row('a')], active_session: session('a') });
  w.click('.refine-proposals-header button');
  const proposal = w.take(api + '/a/propose', 'POST');
  await proposal.reply({ error: 'Forbidden browser origin' }, 403);
  assert.ok(proposal.signal.aborted);
  assert.equal((w.element('#refine-token') as HTMLInputElement).value, '');
  assert.doesNotMatch(w.document.body.textContent!, /Deck a|Forbidden browser origin/);
});

test('switching to creation aborts the read and a busy write keeps its selection', async t => {
  const w = await mountWorkbench(t);
  await w.unlock().reply({ sessions: [row('a'), row('b')], active_session: session('a') });
  w.select('b');
  const loading = w.take(api + '/b');
  w.click('.refine-sidebar button.primary');
  assert.ok(loading.signal.aborted);
  w.click('.refine-new-form button.primary');
  const create = w.take(api, 'POST');
  w.select('a');
  assert.ok(w.element('.refine-new-form button.primary').matches(':disabled'));
  await create.reply(session('new'), 201);
  await loading.reply(session('b'));
  assert.equal(w.header(), 'Deck new v0');
  w.click('.refine-stage-actions button');
  const stage = w.take(api + '/new/run', 'POST');
  w.select('a');
  w.remove('b');
  w.idle();
  await stage.reply(session('new', 1));
  assert.equal(w.header(), 'Deck new v1');
  w.select('a');
  await w.take(api + '/a').reply(session('a'));
  assert.equal(w.header(), 'Deck a v0');
});

test('a denied read locks the owner, and late successes and denials cannot cross an unlock', async t => {
  const w = await mountWorkbench(t);
  await w.unlock().reply({ sessions: [row('a'), row('b'), row('c')], active_session: null });
  const staleSuccess = w.take(api + '/a');
  w.select('b');
  const staleDenial = w.take(api + '/b');
  w.select('c');
  await w.take(api + '/c').reply({ error: 'private error' }, 403);
  assert.doesNotMatch(w.document.body.textContent!, /Deck a|private error/);
  assert.match(w.element('[role=alert]').textContent!, /disabled/);
  assert.ok(staleSuccess.signal.aborted && staleDenial.signal.aborted);
  await w.unlock('b').reply({ sessions: [row('a', 4)], active_session: session('a', 4) });
  await staleSuccess.reply(session('a'));
  await staleDenial.reply({}, 401);
  assert.equal(w.header(), 'Deck a v4');
  assert.equal(w.document.querySelector('#refine-token'), null);
});

test('a new table viewer cannot inherit the previous workbench or its pending detail', async t => {
  const { sockets, window, document, cleanup } = await mountTable('classic');
  t.after(cleanup);
  const w = workbench(t, document);
  const socket = sockets[0];
  act(() => {
    Object.assign(window, { innerWidth: 1440, innerHeight: 900 });
    window.dispatchEvent(new window.Event('resize'));
    socket.onopen?.();
    socket.receive(['Welcome', { room: 'pod-42', viewer: ['Seat', 0], token: 'seat', max_seats: 4 }]);
    socket.receive(OCAML_SERVER_MSG_FIXTURES.find(m => m[0] === 'View')!);
  });
  await act(async () => w.element('button[title^="Multi-stage deck refinement"]').click());
  await w.unlock().reply({ sessions: [row('a'), row('b')], active_session: session('a') });
  w.select('b');
  const pending = w.take(api + '/b');
  act(() => socket.receive(['Welcome', { room: 'pod-42', viewer: ['Spectator'], token: null, max_seats: 4 }]));
  assert.ok(pending.signal.aborted);
  await pending.reply(session('b'));
  assert.equal(document.querySelector('.refine-modal-box, #refine-token'), null);
});
