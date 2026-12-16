// Pure touch-gesture classification shared by the compact (phone / foldable) hand UI.
// Kept DOM-free so it can be unit tested with `node --test`.

/** Movement (px) beyond which a touch is treated as a swipe/drag instead of a tap. */
export const TAP_SLOP_PX = 10;
/** Presses longer than this are long-press inspections (CardTile zoom fires at 420ms), never taps. */
export const TAP_MAX_MS = 380;
/** Upward travel (px) on the collapsed peek strip that opens the hand mid-gesture. */
export const PEEK_SWIPE_OPEN_PX = 16;
/** Release travel (px) still accepted as a "tap" on the big peek strip target (forgiving). */
export const PEEK_TAP_SLOP_PX = TAP_SLOP_PX * 2;
/** Downward travel (px) on the expanded sheet chrome that collapses the hand. */
export const SHEET_SWIPE_CLOSE_PX = 28;
/** Ignore card presses this soon after expanding (suppresses iOS ghost taps on re-laid-out cards). */
export const EXPAND_GHOST_GUARD_MS = 320;

/** A quick, stationary press: safe to treat as an intentional tap on a card. */
export function isCleanTap(dx: number, dy: number, durationMs: number): boolean {
  return Math.hypot(dx, dy) <= TAP_SLOP_PX && durationMs <= TAP_MAX_MS;
}

/** Mostly-vertical upward travel on the collapsed strip that should open the hand. */
export function isPeekSwipeOpen(dx: number, dy: number): boolean {
  return dy <= -PEEK_SWIPE_OPEN_PX && Math.abs(dy) > Math.abs(dx);
}

/** Release on the collapsed strip that counts as a tap-to-open. */
export function isPeekTap(dx: number, dy: number): boolean {
  return Math.hypot(dx, dy) <= PEEK_TAP_SLOP_PX;
}

/** Mostly-vertical downward swipe on the open sheet's chrome that should collapse it. */
export function isSheetSwipeClose(dx: number, dy: number): boolean {
  return dy > SHEET_SWIPE_CLOSE_PX && Math.abs(dy) > Math.abs(dx) * 1.2;
}

/** True while a just-opened sheet should ignore presses (the opening tap's ghost click). */
export function isWithinExpandGhostGuard(nowMs: number, expandedAtMs: number): boolean {
  return nowMs - expandedAtMs < EXPAND_GHOST_GUARD_MS;
}
