import assert from 'node:assert/strict';
import { test } from 'node:test';
import { act } from 'react';
import { LONG_PRESS_INSPECT_MS } from '../engine/touchGestures';
import { mountTable } from './mountTable';
import { OCAML_SERVER_MSG_FIXTURES as frames } from './ocaml_wire_fixtures.generated';

const owner = frames.find(m => m[0] === 'Welcome')!;
const initial = frames.find(m => m[0] === 'View')![1];
const active = frames.find(m => m[0] === 'Rules_state')![1];
const chat = frames.find(m => m[0] === 'Manual_chat_delta')!;

test('manual chat uses the full View path for effects, selection, library, catalog and position acks', async () => {
  const { sockets: [ws], tableStore, document, window, cleanup } = await mountTable('classic');
  const received: unknown[] = [];
  const stop = tableStore.onTableEvents((events, view, seat) => {
    received.push([events, view, seat, tableStore.getViewSnap().version]);
  });
  try {
    act(() => {
      ws.onopen?.();
      ws.receive(owner);
      ws.receive(['View', { ...initial, log_reset: true, events: [] }]);
      // A repeat View at the same version can acknowledge a command.
      ws.receive(['View', {
        ...initial, catalog_reset: false, log_reset: false, card_catalog: [], log: [], events: [],
      }]);
      ws.receive(['Rules_state', { ...active, mode: ['Manual'], phase: ['Lobby'], pending_prompt: null }]);
    });
    assert.equal(ws.url, 'ws://localhost/ws?manual_chat_delta=1');
    assert.deepEqual(JSON.parse(ws.sent[0]), ['Hello', {
      room: 'pod-42', name: 'Alice', token: 'tok_abc123', max_seats: 4,
    }]);
    const before = tableStore.getViewSnap();
    const obj = before.view!.players[0].battlefield[0];
    const tile = document.querySelector<HTMLElement>(`.card-tile[data-object-id="${obj.id}"]`)!;
    const done = Array.from(document.querySelectorAll('button')).find(b => b.textContent === 'Done (No Shuffle)')!;
    act(() => done.click());
    assert.equal(done.isConnected, false);

    // CardTile cancels pending touch inspection and clears hover when a fresh View arrives.
    const timeout = window.setTimeout.bind(window);
    const clear = window.clearTimeout.bind(window);
    let inspectTimer: number | undefined;
    let cancelled = false;
    window.setTimeout = (callback, ms, ...args) => {
      const id = timeout(callback, ms, ...args);
      if (ms === LONG_PRESS_INSPECT_MS) inspectTimer = id;
      return id;
    };
    window.clearTimeout = id => {
      if (id === inspectTimer) cancelled = true;
      clear(id);
    };
    act(() => {
      tile.dispatchEvent(new window.PointerEvent('pointerdown', { bubbles: true, pointerType: 'touch', button: 2 }));
      tableStore.setHovered({ obj, card: tableStore.resolveObjectCard(obj)!, activeFace: 0, anchorX: 20 });
      tableStore.setSelectedMany([obj.id, -1]);
      tableStore.setOptimisticPositions([[obj.id, obj.position]], 8);
      tableStore.setOptimisticPositions([[51, obj.position]], 9);
    });
    assert.ok(inspectTimer);
    assert.equal(cancelled, false);
    assert.ok(tableStore.getHovered());
    act(() => ws.receive(chat));
    const after = tableStore.getViewSnap();
    assert.deepEqual(after, { ...before, version: chat[1].version, canUndo: chat[1].can_undo });
    assert.notEqual(after.view!.players[0].battlefield[0], obj);
    assert.equal(cancelled, true);
    assert.equal(tableStore.getHovered(), null);
    assert.deepEqual([...tableStore.getSelectedIds()], [obj.id]);
    assert.deepEqual([...tableStore.getOptimisticMap().keys()], [51]);
    assert.deepEqual(tableStore.getLogEntries(), [...initial.log, ...chat[1].log]);
    assert.deepEqual(received, [[chat[1].events, initial.view, 0, chat[1].version]]);
    assert.ok(document.querySelector('.modal-header')?.textContent?.includes('Your Library'));

    // A remote chat must not acknowledge our pending move. A regular View still can.
    act(() => ws.receive(['Manual_chat_delta', {
      ...chat[1], version: 14, ack_seq: null, log: [{ ...chat[1].log[0], id: 7 }],
    }]));
    assert.ok(tableStore.getOptimisticMap().has(51));
    act(() => ws.receive(['View', {
      ...initial, version: 15, ack_seq: 9, catalog_reset: false, card_catalog: [], log: [], events: [],
    }]));
    assert.equal(tableStore.getOptimisticMap().size, 0);
    assert.equal(tableStore.getViewSnap().version, 15);
  } finally {
    stop();
    cleanup();
  }
});

test('missing, stale or skipped chat bases reconnect and cannot restore a previous viewer', async () => {
  const { sockets, tableStore, window, cleanup } = await mountTable('classic');
  const events: unknown[] = [];
  const stop = tableStore.onTableEvents(batch => events.push(batch));
  const timeout = window.setTimeout.bind(window);
  let reconnect: (() => void) | undefined;
  window.setTimeout = (callback, ms, ...args) => {
    if (ms !== 1500) return timeout(callback, ms, ...args);
    reconnect = callback as () => void;
    return 12345;
  };
  const watch = frames.find(m => m[0] === 'Welcome' && m[1].viewer[0] === 'Spectator')!;
  try {
    for (const [failure, version] of [
      ['missing', initial.version + 1],
      ['missed reset', initial.version + 1],
      ['stale', initial.version - 1],
      ['duplicate', initial.version],
      ['skipped', initial.version + 2],
      ['skipped before partial view', initial.version + 3],
    ] as const) {
      const ws = sockets.at(-1)!;
      const queued = ws.onmessage!;
      reconnect = undefined;
      act(() => {
        ws.onopen?.();
        ws.receive(owner);
        const reset = failure !== 'missed reset';
        if (!reset) {
          ws.receive(['View', { ...initial, log_reset: true, events: [] }]);
          ws.receive(owner);
        }
        ws.receive(['View', {
          ...initial, catalog_reset: reset, log_reset: reset,
          card_catalog: reset ? initial.card_catalog : [], events: [],
        }]);
        if (failure === 'missing') ws.receive(watch);
        if (failure === 'skipped before partial view') {
          // The board is up to date but the intervening catalog and log deltas were missed.
          ws.receive(['View', {
            ...initial, version: initial.version + 2, catalog_reset: false, log_reset: false,
            card_catalog: [], log: [], events: [],
          }]);
        }
        ws.receive(['Manual_chat_delta', { ...chat[1], version }]);
      });
      assert.equal(ws.readyState, 3, failure);
      assert.equal(tableStore.getViewSnap().view, null);
      assert.equal(tableStore.getViewSnap().catalog.size, 0);
      assert.deepEqual(tableStore.getLogEntries(), []);
      assert.deepEqual(events, []);
      assert.ok(reconnect);
      act(() => reconnect!());
      const fresh = sockets.at(-1)!;
      assert.notEqual(fresh, ws);
      assert.equal(fresh.url, ws.url);
      act(() => {
        fresh.receive(watch);
        queued({ data: JSON.stringify(owner) });
        queued({ data: JSON.stringify(['View', { ...initial, events: [] }]) });
        queued({ data: JSON.stringify(chat) });
        ws.onclose?.();
      });
      assert.deepEqual(tableStore.getViewSnap().viewer, ['Spectator']);
      assert.equal(tableStore.getViewSnap().view, null);
    }
  } finally {
    stop();
    cleanup();
  }
});
