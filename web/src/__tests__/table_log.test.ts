import assert from 'node:assert/strict';
import { beforeEach, test } from 'node:test';
import { queryObjects } from 'node:v8';
import type { VisibleLogEntry } from '../protocol';
import { tableStore } from '../store/tableStore';
import { OCAML_SERVER_MSG_FIXTURES } from './ocaml_wire_fixtures.generated';

const row = (id: number, text = `Action ${id}`): VisibleLogEntry => ({
  id, actor: 0, kind: ['Action'], text,
});
const rows = (first: number, count: number) => Array.from({ length: count }, (_, i) => row(first + i));

beforeEach(() => tableStore.resetSession());

test('only the visible tail of incremental log entries remains reachable', () => {
  // Count live test rows after GC without relying on process-wide heap size.
  class TrackedRow {}
  for (let id = 1; id <= 10_000; id++) {
    tableStore.mergeLogs([Object.assign(new TrackedRow(), row(id))], false);
  }
  assert.equal(queryObjects(TrackedRow), 400);
});

test('log deltas publish one immutable snapshot and ignore repeated and expired IDs', t => {
  tableStore.mergeLogs(rows(1, 3), false);
  const first = tableStore.getLogEntries();
  let notifications = 0;
  t.after(tableStore.subscribe('log', () => notifications++));
  tableStore.mergeLogs([row(3), row(4), row(4, 'duplicate'), row(6)], false);
  assert.deepEqual(first, rows(1, 3));
  assert.deepEqual(tableStore.getLogEntries(), [...rows(1, 4), row(6)]);

  tableStore.mergeLogs(rows(7, 500), false);
  const tail = tableStore.getLogEntries();
  assert.deepEqual(tail, rows(107, 400));
  tableStore.mergeLogs([], false);
  tableStore.mergeLogs([row(1), row(106), row(107), row(506)], false);
  assert.equal(tableStore.getLogEntries(), tail);
  assert.equal(notifications, 2);

  tableStore.mergeLogs([row(1), row(507), row(106), row(508)], false);
  assert.deepEqual(tableStore.getLogEntries(), rows(109, 400));
  assert.equal(tail.length, 400);
  assert.equal(notifications, 3);
});

test('initial and legacy full arrays stay complete until a new delta arrives', () => {
  const initial = rows(1, 500);
  tableStore.mergeLogs(initial, false);
  const snapshot = tableStore.getLogEntries();
  tableStore.mergeLogs([row(1), row(500)], false);
  assert.equal(tableStore.getLogEntries(), snapshot);
  tableStore.mergeLogs([row(501)], false);
  assert.deepEqual(snapshot, initial);
  assert.deepEqual(tableStore.getLogEntries(), rows(102, 400));

  const backfill = rows(1, 502);
  tableStore.mergeLogs(backfill, false);
  assert.deepEqual(tableStore.getLogEntries(), backfill);
  const revised = [row(1, 'updated'), ...backfill.slice(1)];
  tableStore.mergeLogs(revised, false);
  assert.deepEqual(tableStore.getLogEntries(), revised);
});

test('a server log reset can replace or clear history and restart IDs on the same connection', () => {
  const view = OCAML_SERVER_MSG_FIXTURES.find(m => m[0] === 'View')![1];
  const receive = (log: VisibleLogEntry[], log_reset: boolean) =>
    tableStore.applyServerView({ ...view, events: [], catalog_reset: false, log_reset, log });
  receive(rows(1, 600), true);
  receive([], false);
  assert.deepEqual(tableStore.getLogEntries(), rows(1, 600));
  receive([row(1, 'New game')], true);
  receive([row(2)], false);
  assert.deepEqual(tableStore.getLogEntries(), [row(1, 'New game'), row(2)]);
  receive([], true);
  assert.deepEqual(tableStore.getLogEntries(), []);
  receive(rows(1, 3), false);
  assert.deepEqual(tableStore.getLogEntries(), rows(1, 3));
});
