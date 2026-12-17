import assert from 'node:assert/strict';
import { test } from 'node:test';
import { JSDOM } from 'jsdom';
import { act } from 'react';
import type { ServerMsg } from '../protocol';
import { OCAML_SERVER_MSG_FIXTURES } from './ocaml_wire_fixtures.generated';

test('disconnect clears private choices until the reconnecting viewer receives a fresh prompt', async () => {
  const { window } = new JSDOM('<div id="root"></div>', { url: 'http://localhost/?room=pod-42' });
  const { document, localStorage } = window;
  const sockets: Socket[] = [];
  let reconnect: (() => void) | undefined;
  class Socket {
    static readonly OPEN = 1;
    readyState = Socket.OPEN;
    onopen?: () => void;
    onclose?: () => void;
    onmessage?: (event: { data: string }) => void;
    constructor() { sockets.push(this); }
    readonly sent: string[] = [];
    send(data: string) { this.sent.push(data); }
    receive(message: ServerMsg) { this.onmessage?.({ data: JSON.stringify(message) }); }
    close() { this.readyState = 3; this.onclose?.(); }
  }
  class Observer { observe() {} disconnect() {} }
  Object.assign(globalThis, {
    window, document, WebSocket: Socket, IS_REACT_ACT_ENVIRONMENT: true,
    HTMLElement: window.HTMLElement, Element: window.Element, Node: window.Node,
    ResizeObserver: Observer, fetch: async () => new Response('null'),
  });
  Object.defineProperty(globalThis, 'localStorage', { value: localStorage, configurable: true });
  Object.defineProperty(window.HTMLCanvasElement.prototype, 'getContext', { value: () => null });
  localStorage.setItem('quadrille-table:name', 'Alice');
  localStorage.setItem('quadrille-table:token:pod-42', 'tok_abc123');
  // React checks input-event support when the renderer first loads.
  const { createRoot } = await import('react-dom/client');
  const { App } = await import('../App');
  const { tableStore } = await import('../store/tableStore');
  const root = createRoot(document.getElementById('root')!);
  const view = OCAML_SERVER_MSG_FIXTURES.find((m) => m[0] === 'View')!;
  const active = OCAML_SERVER_MSG_FIXTURES.find((m) => m[0] === 'Rules_state')![1];
  const prompt: ServerMsg = ['Rules_state', {
    ...active, awaiting_seat: 0, mulligan_status: [],
    pending_prompt: ['Choose_options', {
      header: 'Cleanup', min_choices: 1, max_choices: 1, options: ['Opt (#115)', 'Brainstorm (#201)'],
    }],
  }];
  const privateVisible = () => Boolean(document.querySelector('.rules-choice-modal')?.textContent?.includes('Opt (#115)'));
  try {
    await act(async () => { root.render(<App />); });
    const owner = sockets[0];
    act(() => {
      owner.onopen?.();
      owner.receive(['Welcome', { room: 'pod-42', viewer: ['Seat', 0], token: 'tok_abc123', max_seats: 4 }]);
      owner.receive(view);
      owner.receive(prompt);
    });
    assert.ok(privateVisible());
    assert.equal(tableStore.getViewSnap().view?.players[0].hand.length, 1);
    const realTimeout = window.setTimeout;
    try {
      window.setTimeout = ((callback: () => void) => { reconnect = callback; return 1; }) as typeof window.setTimeout;
      act(() => owner.close());
    } finally {
      window.setTimeout = realTimeout;
    }
    // A frame queued on the previous socket must not restore the hand.
    act(() => {
      owner.receive(view);
      owner.receive(prompt);
    });
    const privateOptionsAfterClose = privateVisible();
    const previousHandAfterClose = !!tableStore.getViewSnap().view?.players[0].hand.length;
    assert.ok(reconnect);
    act(() => reconnect!());
    const fresh = sockets[1];
    act(() => fresh.onopen?.());
    const privateOptionsBeforeWelcome = privateVisible();
    act(() => fresh.receive(['Welcome', { room: 'pod-42', viewer: ['Spectator'], token: null, max_seats: 4 }]));
    act(() => {
      owner.onopen?.();
      owner.receive(['Welcome', { room: 'pod-42', viewer: ['Seat', 0], token: 'tok_abc123', max_seats: 4 }]);
      owner.receive(view);
      owner.receive(prompt);
      owner.onclose?.();
    });
    assert.deepEqual(tableStore.getViewSnap().viewer, ['Spectator']);
    assert.deepEqual({
      privateOptionsAfterClose,
      previousHandAfterClose,
      privateOptionsBeforeWelcome,
      privateOptionsForSpectator: privateVisible(),
      previousHandAfterSpectatorWelcome: !!tableStore.getViewSnap().view?.players[0].hand.length,
    }, {
      privateOptionsAfterClose: false,
      previousHandAfterClose: false,
      privateOptionsBeforeWelcome: false,
      privateOptionsForSpectator: false,
      previousHandAfterSpectatorWelcome: false,
    });
    act(() => {
      fresh.receive(['Welcome', { room: 'pod-42', viewer: ['Seat', 0], token: 'tok_abc123', max_seats: 4 }]);
      fresh.receive(view);
    });
    assert.equal(privateVisible(), false);
    act(() => fresh.receive(prompt));
    assert.ok(privateVisible());

    const submissions = () => fresh.sent.map(s => JSON.parse(s)).filter(m => m[0] === 'Rules_action');
    const choose = () => {
      act(() => document.querySelector<HTMLButtonElement>('.rules-option-btn')!.click());
      act(() => document.querySelector<HTMLButtonElement>('.rules-choice-modal .modal-footer button')!.click());
    };
    choose();
    assert.equal(submissions().length, 1);
    const { seq, decision_id, action } = submissions()[0][1];
    assert.equal(decision_id, prompt[1].decision_id);
    assert.ok(decision_id != null);
    assert.deepEqual(action, ['Choose_option_indices', { indices: [0] }]);
    assert.equal(privateVisible(), false);
    // An unrelated update can repeat the original prompt before the response.
    act(() => fresh.receive(prompt));
    assert.equal(privateVisible(), false);
    act(() => fresh.receive(['Error', { seq, message: 'Try that decision again' }]));
    assert.ok(privateVisible());
    choose();
    assert.equal(submissions().length, 2);
    assert.equal(submissions()[1][1].decision_id, decision_id);
    // Identical option text in the next decision must remain actionable.
    act(() => fresh.receive(['Rules_state', { ...prompt[1], decision_id: decision_id + 4 }]));
    assert.ok(privateVisible());
    choose();
    assert.equal(submissions().length, 3);
    assert.equal(submissions()[2][1].decision_id, decision_id + 4);
  } finally {
    act(() => root.unmount());
    window.close();
  }
});
