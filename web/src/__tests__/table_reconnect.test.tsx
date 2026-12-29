import assert from 'node:assert/strict';
import { test, type TestContext } from 'node:test';
import { act } from 'react';
import { mountTable } from './mountTable';
import { OCAML_SERVER_MSG_FIXTURES as fixtures } from './ocaml_wire_fixtures.generated';

const owner = fixtures.find(m => m[0] === 'Welcome' && m[1].viewer[0] === 'Seat')!;
const spectator = fixtures.find(m => m[0] === 'Welcome' && m[1].viewer[0] === 'Spectator')!;
const view = fixtures.find(m => m[0] === 'View')![1];

function track(t: TestContext, target: EventTarget, name: string) {
  const added = t.mock.method(target, 'addEventListener');
  const removed = t.mock.method(target, 'removeEventListener');
  return () => added.mock.calls
    .filter(c => c.arguments[0] === name)
    .map(c => c.arguments[1])
    .filter(fn => !removed.mock.calls.some(c => c.arguments[0] === name && c.arguments[1] === fn));
}

async function start(t: TestContext) {
  const { window, document, sockets, tableStore, cleanup } = await mountTable('classic');
  let mounted = true;
  const unmount = () => {
    if (mounted) cleanup();
    mounted = false;
  };
  t.after(unmount);

  let now = 0;
  let hidden = false;
  Object.defineProperty(document, 'hidden', { get: () => hidden });
  t.mock.method(window.performance, 'now', () => now);
  const visibilityListeners = track(t, document, 'visibilitychange');
  const onlineListeners = track(t, window, 'online');
  const setHidden = (value: boolean) => act(() => {
    hidden = value;
    document.dispatchEvent(new window.Event('visibilitychange'));
  });
  const network = (name: 'online' | 'offline') => act(() => {
    Object.defineProperty(window.navigator, 'onLine', { value: name === 'online', configurable: true });
    window.dispatchEvent(new window.Event(name));
  });

  // Deliberately reuse the timer id. A queued callback must only be able to
  // consume its own retry, even while the next one is pending.
  type Timer = { run: () => void; ms: number };
  let timer: (Timer & { at: number }) | null = null;
  let keepalive: Timer | null = null;
  t.mock.method(window, 'setTimeout', (run: () => void, ms: number) => {
    assert.equal(timer, null);
    timer = { run, ms, at: now + ms };
    return 1;
  });
  t.mock.method(window, 'clearTimeout', (id: number) => { if (id === 1) timer = null; });
  t.mock.method(window, 'setInterval', (run: () => void, ms: number) => {
    assert.equal(keepalive, null);
    keepalive = { run, ms };
    return 2;
  });
  t.mock.method(globalThis, 'clearInterval', (id: number) => { if (id === 2) keepalive = null; });

  const current = () => sockets.at(-1)!;
  const onlineHint = (listening: boolean) => {
    const listeners = onlineListeners();
    assert.equal(listeners.length, listening ? 1 : 0);
    return listeners[0] as (() => void) | undefined;
  };
  const pending = (ms: number | null) => {
    assert.equal(timer?.ms ?? null, ms);
    assert.equal(visibilityListeners().length, ms !== null && ms > 1500 ? 1 : 0);
    assert.ok(onlineListeners().length <= 1);
    if (!mounted || ms === 1500) onlineHint(false);
    return timer?.run;
  };
  const nextAttemptAt = () => timer!.at;
  const fire = (ms: number) => {
    const run = pending(ms)!;
    const count = sockets.length;
    now = nextAttemptAt();
    timer = null;
    act(run);
    pending(null);
    assert.equal(sockets.length, count + 1);
    return run;
  };
  const advance = (ms: number) => {
    const end = now + ms;
    if (timer && timer.at <= end) fire(timer.ms);
    now = end;
  };
  const drop = (afterMs = 0) => {
    pending(null);
    advance(afterMs);
    act(() => current().close());
    assert.equal(keepalive, null);
    assert.equal(tableStore.getViewSnap().viewer, null);
    assert.equal(tableStore.getViewSnap().view, null);
  };
  const ping = () => {
    onlineHint(false);
    assert.equal(keepalive?.ms, 25_000);
    keepalive.run();
    assert.equal(JSON.parse(current().sent.at(-1)!)[0], 'Ping');
  };
  act(() => {
    current().onopen?.();
    current().receive(owner);
  });
  return {
    document, window, sockets, tableStore, current, setHidden, network,
    pending, advance, drop, fire, ping, unmount, nextAttemptAt, onlineHint,
  };
}

test('keepalive stays at 25s and visible failures always retry 1500ms after close', async t => {
  const { sockets, setHidden, network, pending, drop, fire, ping } = await start(t);
  setHidden(true);
  network('offline');
  network('online');
  ping();
  setHidden(false);
  ping();
  pending(null);
  assert.equal(sockets.length, 1);
  for (const duration of [0, 250, 5000, 30_000, 60_000, 0]) {
    drop(duration);
    network('online');
    fire(1500);
  }
});

test('only a fresh Welcome resets hidden backoff, including after an open socket fails to join', async t => {
  const { current, setHidden, network, pending, drop, fire, ping, tableStore } = await start(t);
  setHidden(true);
  drop();
  network('online');
  setHidden(false);
  setHidden(true);
  const stale = fire(1500);
  const failed = current();
  act(() => failed.onopen?.());
  drop(250);
  act(() => {
    stale();
    failed.onopen?.();
    failed.receive(owner);
    failed.receive(['View', view]);
    failed.onclose?.();
  });
  assert.equal(tableStore.getViewSnap().view, null);
  // The failed upgrade already took 250ms of the 3s interval.
  fire(2750);
  for (const ms of [6000, 12_000, 24_000, 24_000]) {
    drop();
    fire(ms);
  }
  act(() => {
    current().onopen?.();
    current().receive(spectator);
  });
  assert.deepEqual(tableStore.getViewSnap().viewer, ['Spectator']);
  assert.equal(tableStore.getViewSnap().view, null);
  ping();
  drop();
  fire(1500);
  drop();
  pending(3000);
});

for (const duration of [0, 45_000]) {
  test(`a ${duration}ms hidden upgrade reaches Welcome exactly once`, async t => {
    const { current, setHidden, network, drop, advance, fire, ping, sockets, tableStore } = await start(t);
    setHidden(true);
    drop();
    const stale = fire(1500);
    const retry = current();
    retry.readyState = 0;
    advance(duration);
    network('online');
    act(stale);
    assert.equal(retry.readyState, 0);
    assert.equal(sockets.length, 2);
    act(() => {
      retry.readyState = WebSocket.OPEN;
      retry.onopen?.();
      retry.receive(owner);
    });
    assert.deepEqual(retry.sent.map(s => JSON.parse(s)), [
      ['Hello', { room: 'pod-42', name: 'Alice', token: 'tok_abc123', max_seats: 4 }],
    ]);
    assert.deepEqual(tableStore.getViewSnap().viewer, ['Seat', 0]);
    ping();
  });
}

test('time spent connecting reduces the hidden wait, down to the ordinary retry delay', async t => {
  const { setHidden, drop, fire } = await start(t);
  setHidden(true);
  drop(60_000);
  for (const ms of [1500, 3000, 6000, 12_000]) {
    fire(ms);
    drop();
  }
  fire(24_000);
  for (const [duration, wait] of [[5000, 19_000], [10_000, 14_000], [22_500, 1500], [24_000, 1500]]) {
    drop(duration);
    fire(wait);
  }
});

test('repeated 45s failures preserve the baseline 13 attempts in 600s while hidden', async t => {
  const { setHidden, drop, fire, nextAttemptAt, sockets } = await start(t);
  setHidden(true);
  drop();
  while (nextAttemptAt() <= 600_000) {
    fire(1500);
    drop(45_000);
  }
  assert.equal(sockets.length - 1, 13);
  assert.equal(nextAttemptAt(), 606_000);
});

for (const wake of ['online', 'visible']) {
  test(`${wake} expedites one backed-off retry and queued callbacks cannot race it`, async t => {
    const { sockets, setHidden, network, drop, pending, fire, onlineHint } = await start(t);
    setHidden(true);
    drop();
    fire(1500);
    network('offline');
    drop();
    const stale = pending(3000)!;
    const staleOnline = onlineHint(true)!;
    setHidden(true);
    network('offline');
    assert.equal(sockets.length, 2);
    if (wake === 'visible') setHidden(false);
    else network('online');
    pending(null);
    assert.equal(sockets.length, 3);
    network('online');
    act(stale);
    drop();
    act(stale);
    act(staleOnline);
    assert.equal(sockets.length, 3);
    fire(wake === 'visible' ? 1500 : 6000);
  });
}

test('online every second for 10 minutes can expedite one retry during backoff and one at the cap', async t => {
  const { current, sockets, setHidden, network, onlineHint, drop, fire, pending, advance } = await start(t);
  setHidden(true);
  network('offline');
  drop();
  const starts: number[] = [];
  let connecting = false;
  for (let ms = 250; ms <= 600_000; ms += 250) {
    const count = sockets.length;
    advance(250);
    if (connecting) drop();
    if (ms >= 1000 && ms % 500 === 0) network(ms % 1000 === 0 ? 'online' : 'offline');
    connecting = sockets.length > count;
    if (connecting) {
      assert.equal(sockets.length, count + 1);
      starts.push(ms);
      // Opening a transport without a Welcome does not replenish the hint.
      if (starts.length === 2) act(() => current().onopen?.());
    }
  }
  assert.deepEqual(starts.slice(0, 6), [1500, 2000, 8000, 20_000, 21_750, 45_750]);
  assert.equal(starts.length, 29);
  onlineHint(false);
  pending(23_750);
  setHidden(false);
  pending(null);
  act(() => {
    current().onopen?.();
    current().receive(owner);
  });
  setHidden(true);
  drop();
  fire(1500);
  drop(250);
  network('offline');
  network('online');
  pending(null);
});

for (const duration of [250, 5000, 45_000]) {
  test(`online just before a ${duration}ms failure preserves the socket and the usual retry wait`, async t => {
    const { current, sockets, setHidden, network, advance, drop, fire, pending, onlineHint } = await start(t);
    setHidden(true);
    drop();
    for (const ms of [1500, 2750, 5750]) {
      fire(ms);
      drop(250);
    }
    fire(11_750);
    const attempt = current();
    attempt.readyState = 0;
    network('offline');
    advance(duration - 1);
    network('online');
    pending(null);
    assert.equal(attempt.readyState, 0);
    assert.equal(sockets.length, 5);
    drop(1);
    fire(1500);
    drop(250);
    network('online');
    // A slow failure already got the normal wait, so the hint remains available.
    if (duration === 45_000) pending(null);
    else {
      pending(23_750);
      onlineHint(false);
    }
  });
}

test('a retired handshake listener cannot affect the current or next session', async t => {
  const { setHidden, current, drop, fire, onlineHint, pending, unmount } = await start(t);
  setHidden(true);
  drop();
  fire(1500);
  const stale = onlineHint(true)!;
  drop(250);
  act(stale);
  fire(2750);
  act(stale);
  drop(250);
  fire(5750);
  act(() => {
    current().onopen?.();
    current().receive(owner);
  });
  onlineHint(false);
  act(stale);
  drop();
  fire(1500);
  const last = onlineHint(true)!;
  unmount();
  act(last);
  pending(null);
});

for (const stage of ['handshake', 'backoff']) {
  test(`unmount during ${stage} cancels timers and wake listeners`, async t => {
    const { sockets, setHidden, pending, drop, fire, unmount } = await start(t);
    setHidden(true);
    drop();
    const first = fire(1500);
    if (stage === 'backoff') drop();
    const stale = stage === 'backoff' ? pending(3000)! : first;
    unmount();
    pending(null);
    act(stale);
    assert.equal(sockets.length, 2);
    assert.equal(sockets[1].readyState, 3);
  });
}

test('leaving during backoff cannot reconnect the old room after joining another', async t => {
  const { document, window, sockets, current, setHidden, network, pending, drop, fire } = await start(t);
  act(() => current().receive(['View', { ...view, events: [] }]));
  act(() => document.querySelector<HTMLButtonElement>('[aria-label="Open table menu"]')!.click());
  setHidden(true);
  drop();
  fire(1500);
  drop();
  const stale = pending(3000)!;
  const leave = [...document.querySelectorAll('button')].find(b => b.textContent === 'Leave Room');
  act(() => leave!.click());
  pending(null);
  network('online');
  assert.equal(sockets.length, 2);
  const room = document.querySelector<HTMLInputElement>('input[placeholder="e.g. friday-night"]')!;
  act(() => {
    Object.getOwnPropertyDescriptor(window.HTMLInputElement.prototype, 'value')!.set!.call(room, 'other-pod');
    room.dispatchEvent(new window.Event('input', { bubbles: true }));
  });
  act(() => document.querySelector<HTMLButtonElement>('.lobby-card button[type=submit]')!.click());
  act(() => {
    stale();
    sockets[1].onclose?.();
    current().onopen?.();
  });
  assert.equal(sockets.length, 3);
  assert.deepEqual(JSON.parse(current().sent[0]), ['Hello', { room: 'other-pod', name: 'Alice', max_seats: 4 }]);
  drop();
  fire(1500);
});
