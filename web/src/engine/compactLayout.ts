import type { Position, Seat } from '../protocol';

interface SeatInfo {
  seat: Seat;
}

/** Preserve clockwise order and keep eliminated boards available for inspection.
 *  Pass life-status metadata only for compact, rules-enforced games. */
export function getOpponentBoards<T extends SeatInfo>(
  players: T[],
  selectedSeat: Seat | null,
  pinnedSeat: Seat | null,
  activeSeat: Seat | undefined,
  metadata?: ReadonlyMap<Seat, { alive: boolean }>,
) {
  const opponents: T[] = [];
  const eliminatedOpponents: T[] = [];
  for (const player of players) {
    // A zero life total alone doesn't establish elimination.
    if (metadata?.get(player.seat)?.alive === false) eliminatedOpponents.push(player);
    else opponents.push(player);
  }
  const pinnedOpponent = opponents.find((p) => p.seat === pinnedSeat);
  const activeOpponent = opponents.find((p) => p.seat === activeSeat);
  const activeCarouselOpponent =
    opponents.find((p) => p.seat === selectedSeat) ??
    pinnedOpponent ?? activeOpponent ?? opponents[0] ?? null;
  return { opponents, eliminatedOpponents, pinnedOpponent, activeOpponent, activeCarouselOpponent };
}

/** Count distinct targets, including the seat itself when a player is a legal target. */
export function boardTargetCount(
  player: SeatInfo & { battlefield: ReadonlyArray<{ id: number }> },
  targets: { legalSeats: ReadonlySet<Seat>; legalObjectIds: ReadonlySet<number> } | null,
): number {
  if (!targets) return 0;
  let count = targets.legalSeats.has(player.seat) ? 1 : 0;
  for (const obj of player.battlefield) {
    if (targets.legalObjectIds.has(obj.id)) count++;
  }
  return count;
}

// Allow for the angle of the outer cards as well as a 44px exposed tap area.
export function needsHandScroller(width: number, cardWidth: number, count: number): boolean {
  return count > 1 && width - cardWidth - 44 < (count - 1) * 48;
}

/**
 * The rules server wraps its bottom lane after nine cards. Both rows can clamp to
 * the same bottom edge on a phone. Space just the visible hosts in draw order,
 * keeping their attachments with them and leaving manual positions untouched.
 */
export function spreadWrappedLands(positions: Position[]): Position[] {
  const bottom = 2.75;
  if (!positions.some((p) => p.y > bottom)) return positions;
  const count = positions.filter((p) => p.y >= bottom).length;
  if (count <= 1) return positions;
  let col = 0;
  const step = Math.min(1.25, 10 / (count - 1));
  return positions.map((p) => p.y < bottom ? p : { x: 0.2 + col++ * step, y: bottom });
}
