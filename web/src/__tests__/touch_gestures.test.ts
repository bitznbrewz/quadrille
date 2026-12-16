// Native Node 26 TypeScript tests for the compact hand's touch-gesture classification.

// @ts-ignore -- @types/node is not in web/devDependencies; Node 26 provides built-in node:* modules at runtime.
import { describe, it } from 'node:test';
// @ts-ignore -- built-in Node 26 module
import assert from 'node:assert/strict';

import {
  EXPAND_GHOST_GUARD_MS,
  PEEK_SWIPE_OPEN_PX,
  SHEET_SWIPE_CLOSE_PX,
  TAP_MAX_MS,
  TAP_SLOP_PX,
  isCleanTap,
  isPeekSwipeOpen,
  isPeekTap,
  isSheetSwipeClose,
  isWithinExpandGhostGuard,
} from '../engine/touchGestures.ts';

describe('compact hand touch gestures', () => {
  it('treats only quick, stationary presses as card taps', () => {
    assert.equal(isCleanTap(0, 0, 90), true);
    assert.equal(isCleanTap(TAP_SLOP_PX, 0, TAP_MAX_MS), true);
    // A swipe across the hand never plays a card.
    assert.equal(isCleanTap(TAP_SLOP_PX + 1, 0, 90), false);
    assert.equal(isCleanTap(0, -40, 120), false);
    // A long-press (CardTile inspect zoom fires at 420ms) never plays a card.
    assert.equal(isCleanTap(0, 0, TAP_MAX_MS + 1), false);
    assert.ok(TAP_MAX_MS < 420, 'tap window must close before the long-press inspect zoom');
  });

  it('opens the collapsed strip on any tap, including slightly sloppy thumbs', () => {
    assert.equal(isPeekTap(0, 0), true);
    assert.equal(isPeekTap(12, 9), true);
    assert.equal(isPeekTap(30, 0), false);
  });

  it('opens the collapsed strip on a mostly-vertical swipe up', () => {
    assert.equal(isPeekSwipeOpen(0, -PEEK_SWIPE_OPEN_PX), true);
    assert.equal(isPeekSwipeOpen(6, -24), true);
    assert.equal(isPeekSwipeOpen(0, -(PEEK_SWIPE_OPEN_PX - 1)), false);
    // Swipe down or sideways does not open.
    assert.equal(isPeekSwipeOpen(0, 40), false);
    assert.equal(isPeekSwipeOpen(-40, -20), false);
  });

  it('collapses the open sheet on a mostly-vertical swipe down', () => {
    assert.equal(isSheetSwipeClose(0, SHEET_SWIPE_CLOSE_PX + 1), true);
    assert.equal(isSheetSwipeClose(10, 60), true);
    assert.equal(isSheetSwipeClose(0, SHEET_SWIPE_CLOSE_PX), false);
    assert.equal(isSheetSwipeClose(0, -60), false);
    // Horizontal hand reorder drags never collapse the sheet.
    assert.equal(isSheetSwipeClose(80, 40), false);
  });

  it('guards against the opening tap ghost-clicking a re-laid-out card', () => {
    const openedAt = 1_000;
    assert.equal(isWithinExpandGhostGuard(openedAt + 10, openedAt), true);
    assert.equal(isWithinExpandGhostGuard(openedAt + EXPAND_GHOST_GUARD_MS - 1, openedAt), true);
    assert.equal(isWithinExpandGhostGuard(openedAt + EXPAND_GHOST_GUARD_MS, openedAt), false);
    // Never-opened sheet (expandedAt = 0) is not guarded.
    assert.equal(isWithinExpandGhostGuard(50_000, 0), false);
  });
});
