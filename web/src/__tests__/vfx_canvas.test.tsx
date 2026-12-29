import assert from 'node:assert/strict';
import { test, type TestContext } from 'node:test';
import { JSDOM } from 'jsdom';
import { act } from 'react';
import { createRoot } from 'react-dom/client';
import type { Arrow } from '../protocol';
import { tableStore } from '../store/tableStore';

async function mountCanvas(t: TestContext) {
  const { window } = new JSDOM('<div id="root"></div>', {
    url: 'http://localhost/', pretendToBeVisual: true,
  });
  const { document } = window;
  const frames = new Map<number, FrameRequestCallback>();
  let id = 0;
  Object.assign(globalThis, {
    window, document, IS_REACT_ACT_ENVIRONMENT: true,
    requestAnimationFrame(fn: FrameRequestCallback) { frames.set(++id, fn); return id; },
    cancelAnimationFrame(key: number) { frames.delete(key); },
  });
  // The sound engine reads its preferences at import time.
  Object.defineProperty(globalThis, 'localStorage', { value: window.localStorage, configurable: true });
  const { getVfxActiveCounts, VfxCanvas } = await import('../components/VfxCanvas');

  const lines: number[][] = [];
  let from: number[] = [];
  const ctx = {
    setTransform() {}, clearRect() {}, beginPath() {}, save() {}, restore() {},
    lineTo() {}, closePath() {}, stroke() {}, arc() {}, fill() {},
    moveTo(x: number, y: number) { from = [x, y]; },
    quadraticCurveTo(_cx: number, _cy: number, x: number, y: number) { lines.push([...from, x, y]); },
  };
  Object.defineProperty(window.HTMLCanvasElement.prototype, 'getContext', { value: () => ctx });
  const root = createRoot(document.getElementById('root')!);
  t.after(() => {
    act(() => root.unmount());
    window.close();
    assert.equal(frames.size, 0);
  });
  function render(arrows: Arrow[], version = 1, focusKey = 0) {
    act(() => root.render(<VfxCanvas arrows={arrows} version={version} focusKey={focusKey} />));
  }
  render([]);
  const single = t.mock.method(document, 'querySelector');
  const batch = t.mock.method(document, 'querySelectorAll');
  const queries = () => single.mock.callCount() + batch.mock.callCount();

  function anchor(tokens: string, x: number, y: number, width = 20, height = 10) {
    const el = document.createElement('div');
    el.setAttribute('data-arrow-anchor', tokens);
    const rect = new window.DOMRect(x, y, width, height);
    const measure = t.mock.fn(() => rect);
    el.getBoundingClientRect = measure;
    document.body.append(el);
    return { el, rect, reads: () => measure.mock.callCount() };
  }
  function frame(now: number) {
    assert.equal(frames.size, 1);
    const [tick] = frames.values();
    frames.clear();
    lines.length = 0;
    tick(now);
    // Each beam has an outer stroke and a core stroke with the same endpoints.
    return lines.filter((_, i) => i % 2 === 0);
  }
  function hide(hidden: boolean) {
    Object.defineProperty(document, 'hidden', { value: hidden, configurable: true });
    document.dispatchEvent(new window.Event('visibilitychange'));
  }
  return { window, frames, render, queries, anchor, frame, hide, getVfxActiveCounts };
}

test('one scan prefers the first drawer match and measures each selected element once', async (t) => {
  const { anchor, render, frame, queries } = await mountCanvas(t);
  const board = anchor('obj:1 obj:2', 0, 0);
  const group = anchor('stack:7\tplayer:3\nobj:4', 100, 200);
  const duplicate = anchor('player:3', 300, 400);
  const drawer = anchor('drawer:obj:1', 40, 50);
  const secondDrawer = anchor('drawer:obj:1', 60, 70);
  const hidden = anchor('drawer:obj:2', 0, 0, 0, 0);
  render([
    { source: ['Object', 1], target: ['Player', 3] },
    { source: ['Stack_item', 7], target: ['Object', 1] },
    { source: ['Object', 4], target: ['Stack_item', 7] },
    { source: ['Object', 2], target: ['Player', 3] },
    { source: ['Object', 2], target: ['Object', 1] },
  ]);
  assert.deepEqual(frame(1000), [[50, 55, 110, 205], [110, 205, 50, 55], [110, 205, 110, 205]]);
  assert.equal(queries(), 1);
  assert.deepEqual([board, duplicate, secondDrawer].map(a => a.reads()), [0, 0, 0]);
  assert.deepEqual([group, drawer, hidden].map(a => a.reads()), [1, 1, 1]);
});

test('scans follow motion, resize, removal and replacement without polling idle or hidden tabs', async (t) => {
  const { window, frames, anchor, render, frame, queries, hide } = await mountCanvas(t);
  const arrows: Arrow[] = [{ source: ['Object', 1], target: ['Player', 2] }];
  const source = anchor('obj:1', 0, 0);
  const player = anchor('player:2', 40, 50);
  assert.equal(frames.size, 0);
  render(arrows);
  assert.deepEqual(frame(1000), [[10, 5, 50, 55]]);
  source.rect.x = 80;
  assert.deepEqual(frame(1016), [[10, 5, 50, 55]]);
  assert.equal(queries(), 1);
  assert.deepEqual(frame(1101), [[90, 5, 50, 55]]);
  player.el.remove();
  window.dispatchEvent(new window.Event('resize'));
  assert.deepEqual(frame(1117), []);
  assert.equal(frames.size, 0);
  anchor('player:2', 60, 70);
  render(arrows, 2);
  assert.deepEqual(frame(1133), [[90, 5, 70, 75]]);
  anchor('drawer:obj:1', 30, 30);
  render(arrows, 2, 1);
  assert.deepEqual(frame(1149), [[40, 35, 70, 75]]);
  hide(true);
  assert.deepEqual(frame(1300), []);
  render(arrows, 3, 1);
  assert.equal(frames.size, 0);
  assert.equal(queries(), 5);
  hide(false);
  assert.deepEqual(frame(1316), [[40, 35, 70, 75]]);
  render([]);
  assert.deepEqual(frame(1332), []);
  assert.equal(frames.size, 0);
  assert.equal(queries(), 6);
});

test('table events share one lazy lookup per batch, including multiple attackers', async (t) => {
  const { anchor, frame, queries, frames, getVfxActiveCounts } = await mountCanvas(t);
  const group = anchor('obj:1 obj:2', 10, 20);
  tableStore.emitSyntheticEvents([['Chat_posted', { seat: 0, message: 'Hi' }]]);
  assert.equal(queries(), 0);
  assert.equal(frames.size, 0);
  tableStore.emitSyntheticEvents([
    ['Tapped', { object_id: 1, tapped: true, seat: 0 }],
    ['Tapped', { object_id: 2, tapped: true, seat: 0 }],
    ['Attackers_declared', { attacker_ids: [1, 2], seat: 0, target_seat: 1 }],
  ]);
  frame(1000);
  assert.equal(getVfxActiveCounts().shockwaves, 4);
  assert.equal(queries(), 1);
  assert.equal(group.reads(), 1);
  const drawer = anchor('drawer:obj:1', 40, 50);
  tableStore.emitSyntheticEvents([['Tapped', { object_id: 1, tapped: false, seat: 0 }]]);
  assert.equal(queries(), 2);
  assert.equal(drawer.reads(), 1);
});
