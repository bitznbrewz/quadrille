import assert from 'node:assert/strict';
import { test, type TestContext } from 'node:test';
import { act } from 'react';
import type { VisibleLogEntry } from '../protocol';
import { mountTable } from './mountTable';
import { OCAML_SERVER_MSG_FIXTURES } from './ocaml_wire_fixtures.generated';

const welcome = OCAML_SERVER_MSG_FIXTURES.find(m => m[0] === 'Welcome')![1];
const view = OCAML_SERVER_MSG_FIXTURES.find(m => m[0] === 'View')![1];
const active = OCAML_SERVER_MSG_FIXTURES.find(m => m[0] === 'Rules_state')![1];
const emptyView = { ...view, view: { ...view.view, library_view: null }, log: [], events: [] };

async function openChat(t: TestContext, board: 'classic' | 'observatory') {
  const table = await mountTable(board);
  t.after(table.cleanup);
  const { document, window, sockets, tableStore } = table;
  const socket = sockets[0];
  act(() => {
    socket.onopen?.();
    socket.receive(['Welcome', welcome]);
    socket.receive(['View', emptyView]);
    if (board === 'observatory') socket.receive(['Rules_state', active]);
    else tableStore.setChatDrawerOpen(true);
  });
  if (board === 'observatory') {
    act(() => document.querySelector<HTMLButtonElement>('[aria-label="Log and chat"]')!.click());
  }
  const input = document.querySelector<HTMLInputElement>('.chat-form input')!;
  const send = document.querySelector<HTMLButtonElement>('.chat-form button')!;
  const setValue = Object.getOwnPropertyDescriptor(window.HTMLInputElement.prototype, 'value')!.set!;
  const type = (draft: string) => act(() => {
    setValue.call(input, draft);
    input.dispatchEvent(new window.Event('input', { bubbles: true }));
  });
  const tab = (name: string) => act(() => {
    Array.from(document.querySelectorAll<HTMLButtonElement>('.side-tabs button'))
      .find(button => button.textContent === name)!.click();
  });
  return { ...table, socket, input, send, type, tab };
}

test('editing and sending a draft never reclassifies the displayed log', async t => {
  const { tableStore, document, socket, input, send, type } = await openChat(t, 'observatory');
  // Count reads instead of timing React or relying on DOM mutations (React can reuse every node).
  let reads = 0;
  const action: VisibleLogEntry = {
    id: 1, actor: 0, kind: ['Action'],
    get text() { reads++; return 'Alice attacks.'; },
  };
  act(() => tableStore.mergeLogs([action], true));
  assert.ok(document.querySelector('.log-item.log-tone-damage'));
  assert.ok(reads > 0);
  reads = 0;
  type('   ');
  assert.ok(send.disabled);
  act(() => input.form!.requestSubmit());
  assert.equal(input.value, '   ');
  type('  hello  ');
  assert.equal(send.disabled, false);
  assert.equal(reads, 0);
  act(() => socket.receive(['View', { ...emptyView, log_reset: false }]));
  act(() => send.click());
  assert.deepEqual(socket.sent.slice(1).map(s => JSON.parse(s)), [
    ['Command', { seq: 1, command: ['Chat', { message: 'hello' }] }],
  ]);
  assert.equal(input.value, '');
  assert.ok(send.disabled);
  assert.equal(reads, 0);
});

test('tabs, incremental entries and same-length resets update the list without losing a draft', async t => {
  const { document, socket, input, type, tab } = await openChat(t, 'classic');
  const list = document.querySelector<HTMLElement>('.log-list')!;
  Object.defineProperty(list, 'scrollHeight', { value: 500 });
  const rows = () => Array.from(list.children, row => row.textContent);
  const draws: VisibleLogEntry[] = [
    { id: 1, actor: 0, kind: ['Action'], text: 'Alice draws a card.' },
    { id: 2, actor: 0, kind: ['Action'], text: 'Alice draws a card.' },
  ];
  act(() => socket.receive(['Log', { entries: [
    ...draws, { id: 3, actor: 1, kind: ['Chat'], text: 'Hi' },
  ] }]));
  assert.deepEqual(rows(), ['Alice draws 2 cards.', 'Hi']);
  assert.equal(list.scrollTop, 500);
  list.scrollTop = 42;
  type('still typing');
  assert.equal(list.scrollTop, 42);
  tab('Log');
  assert.deepEqual(rows(), ['Alice draws 2 cards.']);
  tab('Chat');
  assert.deepEqual(rows(), ['Hi']);
  list.scrollTop = 42;
  act(() => socket.receive(['Log', { entries: [{ id: 4, actor: 0, kind: ['Chat'], text: 'Hello' }] }]));
  assert.deepEqual(rows(), ['Hi', 'Hello']);
  assert.equal(list.scrollTop, 500);
  list.scrollTop = 42;
  act(() => socket.receive(['View', { ...emptyView, log_reset: true, log: [
    ...draws,
    { id: 3, actor: 1, kind: ['Chat'], text: 'New' },
    { id: 4, actor: 0, kind: ['Chat'], text: 'History' },
  ] }]));
  assert.deepEqual(rows(), ['New', 'History']);
  assert.equal(list.scrollTop, 42);
  tab('All');
  assert.deepEqual(rows(), ['Alice draws 2 cards.', 'New', 'History']);
  assert.equal(input.value, 'still typing');
});

test('reopening the drawer shows entries received while closed and starts with an empty draft', async t => {
  const { document, socket, type } = await openChat(t, 'observatory');
  type('unsent');
  act(() => document.querySelector<HTMLButtonElement>('[aria-label="Close log and chat"]')!.click());
  assert.equal(document.querySelector('.chat-form'), null);
  act(() => socket.receive(['Log', { entries: [{ id: 1, actor: 1, kind: ['Chat'], text: 'Hello' }] }]));
  act(() => document.querySelector<HTMLButtonElement>('[aria-label="Log and chat"]')!.click());
  assert.equal(document.querySelector('.log-item')?.textContent, 'Hello');
  assert.equal(document.querySelector<HTMLInputElement>('.chat-form input')?.value, '');
});

test('reconnect clears rows and only a seated viewer can send the retained draft', async t => {
  const { document, window, sockets, socket, input, send, type } = await openChat(t, 'classic');
  act(() => socket.receive(['Log', { entries: [{ id: 1, actor: 0, kind: ['Chat'], text: 'Previous' }] }]));
  type('draft');
  let reconnect: (() => void) | undefined;
  const timer = t.mock.method(window, 'setTimeout', (callback: () => void) => { reconnect = callback; return 1; });
  act(() => socket.close());
  timer.mock.restore();
  assert.equal(document.querySelector('.log-item'), null);
  assert.ok(input.disabled && send.disabled);
  assert.ok(reconnect);
  act(() => reconnect!());
  const fresh = sockets[1];
  act(() => {
    fresh.onopen?.();
    fresh.receive(['Welcome', { ...welcome, viewer: ['Spectator'], token: null }]);
  });
  assert.ok(input.disabled && send.disabled);
  act(() => input.form!.requestSubmit());
  assert.equal(input.value, 'draft');
  assert.equal(fresh.sent.length, 1);
  act(() => fresh.receive(['Welcome', { ...welcome, viewer: ['Seat', 1] }]));
  assert.equal(input.disabled, false);
  act(() => send.click());
  assert.equal(socket.sent.length, 1);
  assert.deepEqual(JSON.parse(fresh.sent[1]), ['Command', { seq: 1, command: ['Chat', { message: 'draft' }] }]);
  assert.equal(input.value, '');
});

test('a full reset stays readable across tabs until the first delta trims it to 400 rows', async t => {
  const { document, socket, tab } = await openChat(t, 'classic');
  const list = document.querySelector<HTMLElement>('.log-list')!;
  const rows = () => Array.from(list.querySelectorAll('.log-item'), row => row.textContent);
  const history: VisibleLogEntry[] = Array.from({ length: 512 }, (_, i) => ({
    id: i + 1, actor: 0, kind: i % 7 === 0 ? ['Chat'] : ['Action'], text: `Entry ${i + 1}`,
  }));

  assert.equal(list.textContent, '');
  act(() => socket.receive(['View', { ...emptyView, log_reset: true, log: history }]));
  assert.deepEqual(rows(), history.map(entry => entry.text));
  const firstChat = list.firstElementChild;
  tab('Chat');
  assert.deepEqual(rows(), history.filter(entry => entry.kind[0] === 'Chat').map(entry => entry.text));
  assert.ok(list.firstElementChild === firstChat, 'filtering should retain matching rows');
  tab('All');
  assert.deepEqual(rows(), history.map(entry => entry.text));

  const last = list.lastElementChild;
  const next: VisibleLogEntry = { id: history.length + 1, actor: 1, kind: ['Chat'], text: 'Latest' };
  act(() => socket.receive(['View', { ...emptyView, log_reset: false, log: [next] }]));
  assert.deepEqual(rows(), [...history.slice(-399), next].map(entry => entry.text));
  assert.ok(list.lastElementChild?.previousElementSibling === last, 'the retained tail should stay mounted');
});
