// @ts-ignore -- built-in Node modules are available to the test runner.
import { describe, it } from 'node:test';
// @ts-ignore -- built-in Node module
import assert from 'node:assert/strict';

import {
  boardTargetCount,
  getOpponentBoards,
  needsHandScroller,
  spreadWrappedLands,
} from '../engine/compactLayout.ts';

describe('compact card layout', () => {
  it('switches to scrolling before cards in the fan lose their tap area', () => {
    // Expanded stage widths inside the two Duo layouts, with 100px cards.
    assert.equal(needsHandScroller(359, 100, 5), false);
    assert.equal(needsHandScroller(359, 100, 6), true);
    assert.equal(needsHandScroller(748, 100, 9), false);
    for (const width of [359, 748]) {
      assert.equal(needsHandScroller(width, 100, 26), true);
    }
    assert.equal(needsHandScroller(0, 100, 1), false);
  });

  it('leaves one-row boards alone and spreads wrapped lands without moving other lanes', () => {
    const creature = { x: 2, y: 0.12 };
    const artifact = { x: 4, y: 1.45 };
    const row = Array.from({ length: 9 }, (_, i) => ({ x: 0.2 + 1.25 * i, y: 2.75 }));
    assert.equal(spreadWrappedLands(row), row);
    const board = [creature, ...row, artifact, { x: 0.2, y: 3.25 }, { x: 1.45, y: 3.25 }];
    const layout = spreadWrappedLands(board);
    assert.equal(layout[0], creature);
    assert.equal(layout[10], artifact);
    const lands = layout.filter((p) => p.y === 2.75);
    assert.equal(lands.length, 11);
    assert.ok(lands.every((p, i) => i === 0 || p.x > lands[i - 1].x));
    assert.ok(lands[10].x <= 10.2);
    assert.equal(board[11].y, 3.25, 'never mutate the authoritative positions');
  });
});

describe('compact opponent navigation', () => {
  const clockwise = [{ seat: 3, life: 40 }, { seat: 0, life: 0 }, { seat: 1, life: 7 }];
  const out = new Map([[0, { alive: false }]]);

  it('keeps the pinned board while allowing a temporary visit to another seat', () => {
    const result = getOpponentBoards(clockwise, 3, 0, 1);
    assert.equal(result.activeCarouselOpponent?.seat, 3);
    assert.equal(result.pinnedOpponent?.seat, 0);
    assert.equal(getOpponentBoards(clockwise, null, 0, 1).activeCarouselOpponent?.seat, 0);
  });

  it('only removes a confirmed elimination and drops a stale pin or selection', () => {
    assert.deepEqual(getOpponentBoards(clockwise, 0, 0, 1, new Map()).opponents, clockwise);
    const live = getOpponentBoards(clockwise, 0, 0, 1, out);
    assert.deepEqual(live.opponents.map((p) => p.seat), [3, 1]);
    assert.deepEqual(live.eliminatedOpponents.map((p) => p.seat), [0]);
    assert.equal(live.pinnedOpponent, undefined);
    assert.equal(live.activeCarouselOpponent?.seat, 1);
    assert.equal(getOpponentBoards(clockwise, 0, 3, 1, out).activeCarouselOpponent?.seat, 3);
    assert.equal(getOpponentBoards([clockwise[1]], 0, 0, 0, out).activeCarouselOpponent, null);
  });

  it('counts only legal players and permanents on the indicated board', () => {
    const targets = { legalSeats: new Set([3]), legalObjectIds: new Set([20, 30, 31]) };
    const board = { seat: 3, battlefield: [{ id: 30 }, { id: 31 }, { id: 32 }] };
    assert.equal(boardTargetCount(board, targets), 3);
    assert.equal(boardTargetCount({ seat: 0, battlefield: [] }, targets), 0);
    assert.equal(boardTargetCount(board, null), 0);
  });
});
