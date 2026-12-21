import {
  BOARD_LOGICAL_COLS,
  BOARD_LOGICAL_ROWS,
  CardRef,
  Position,
  Seat,
  VisibleObject,
  activeFace,
  resolveCard,
} from '../protocol';

export function isAutoStackable(
  obj: VisibleObject,
  card: CardRef | null,
  hasAttachments: boolean,
): boolean {
  if (!card) return false;
  if (obj.tapped || obj.face_down || obj.is_commander || obj.attached_to !== null) return false;
  if (hasAttachments || obj.prepared_spell || obj.rules_status || obj.flipped || obj.does_not_untap) return false;
  if (obj.note.trim().length > 0) return false;
  if (Object.keys(obj.counters).length > 0) return false;
  if ((obj.stack_count ?? 1) > 1) return false;
  if (card.is_token) return true;
  const tl = card.type_line.toLowerCase();
  return card.is_land && tl.includes('basic');
}

// Catalog IDs can change on reconnect. Same-name tokens (e.g. Wurmcoil
// Engine's two Wurms) are interchangeable only when their faces match.
function stackKey(seat: Seat, obj: VisibleObject, card: CardRef): string {
  if (!card.is_token) return `${seat}:${card.name}`;
  const face = activeFace(card, obj.active_face);
  const traits = [
    obj.owner, card.name, card.is_land, face.name, face.type_line, face.oracle_text,
    face.mana_cost, face.power, face.toughness, face.loyalty, face.image_uri,
  ];
  return `${seat}:token:${JSON.stringify(traits)}`;
}

export function computeAutoStackGroups(
  objects: VisibleObject[],
  catalog: ReadonlyMap<number, CardRef>,
  seat: Seat,
  autoStackIdentical: boolean,
  expandedStacks: ReadonlySet<string>,
): {
  hiddenByStack: Map<number, number>;
  stackSizeForRep: Map<number, { count: number; key: string }>;
} {
  const hiddenByStack = new Map<number, number>();
  const stackSizeForRep = new Map<number, { count: number; key: string }>();
  if (!autoStackIdentical) return { hiddenByStack, stackSizeForRep };

  const byId = new Set<number>();
  const hostsWithKids = new Set<number>();
  for (const o of objects) byId.add(o.id);
  for (const o of objects) {
    if (o.attached_to !== null && byId.has(o.attached_to)) {
      hostsWithKids.add(o.attached_to);
    }
  }

  const buckets = new Map<string, VisibleObject[]>();
  for (const o of objects) {
    const card = resolveCard(o, catalog);
    if (card && isAutoStackable(o, card, hostsWithKids.has(o.id))) {
      const gKey = stackKey(seat, o, card);
      const arr = buckets.get(gKey) ?? [];
      arr.push(o);
      buckets.set(gKey, arr);
    }
  }
  buckets.forEach((group, gKey) => {
    if (group.length > 1 && !expandedStacks.has(gKey)) {
      group.sort((a, b) => a.id - b.id);
      const rep = group[0];
      stackSizeForRep.set(rep.id, { count: group.length, key: gKey });
      for (let i = 1; i < group.length; i++) {
        hiddenByStack.set(group[i].id, rep.id);
      }
    }
  });
  return { hiddenByStack, stackSizeForRep };
}

type Lane = 'creatures' | 'artifacts_enchantments' | 'lands';

function classifyPermanent(obj: VisibleObject, card: CardRef | null): Lane {
  const tl = (card?.type_line ?? '').toLowerCase();
  if (card?.is_land || (tl.includes('land') && !tl.includes('creature'))) {
    return 'lands';
  }
  if (tl.includes('creature') || tl.includes('planeswalker') || obj.is_commander) {
    return 'creatures';
  }
  return 'artifacts_enchantments';
}

/**
 * Phase 5 "Tidy Board" (Auto-Lanes) layout engine.
 * Organizes a player's battlefield into three clean logical lanes in card units (0..12 x 0..4):
 * - Top lane (y ~ 0.12): Creatures & Planeswalkers (Commanders leftmost)
 * - Mid lane (y ~ 1.45): Artifacts, Enchantments, Battles, Other nonlands
 * - Bottom lane (y ~ 2.78): Lands (grouped by card name)
 *
 * Attached cards (Auras/Equipment) follow their hosts automatically and aren't scattered.
 */
export function computeAutoLaneMoves(
  battlefield: VisibleObject[],
  catalog: ReadonlyMap<number, CardRef>,
  hiddenByStack: ReadonlyMap<number, number> = new Map(),
): Array<[number, Position]> {
  const hostIds = new Set(battlefield.map((o) => o.id));
  const topLevel = battlefield.filter(
    (o) =>
      (o.attached_to === null || !hostIds.has(o.attached_to)) &&
      !hiddenByStack.has(o.id),
  );

  const creatures: VisibleObject[] = [];
  const mid: VisibleObject[] = [];
  const lands: VisibleObject[] = [];

  for (const obj of topLevel) {
    const card = resolveCard(obj, catalog);
    const lane = classifyPermanent(obj, card);
    if (lane === 'creatures') creatures.push(obj);
    else if (lane === 'lands') lands.push(obj);
    else mid.push(obj);
  }

  const nameOf = (o: VisibleObject) => resolveCard(o, catalog)?.name ?? '';

  creatures.sort((a, b) => {
    if (a.is_commander !== b.is_commander) return a.is_commander ? -1 : 1;
    return nameOf(a).localeCompare(nameOf(b)) || a.id - b.id;
  });
  mid.sort((a, b) => nameOf(a).localeCompare(nameOf(b)) || a.id - b.id);
  lands.sort((a, b) => nameOf(a).localeCompare(nameOf(b)) || a.id - b.id);

  const moves: Array<[number, Position]> = [];
  const placedPos = new Map<number, Position>();

  const layoutRow = (items: VisibleObject[], baseY: number, maxSpanY: number) => {
    if (items.length === 0) return;
    const maxPerRow = Math.max(10, Math.ceil(items.length / (items.length > 14 ? 2 : 1)));
    const rows = items.length > maxPerRow ? 2 : 1;
    const perRow = Math.ceil(items.length / rows);

    for (let idx = 0; idx < items.length; idx++) {
      const r = Math.floor(idx / perRow);
      const c = idx % perRow;
      const countInThisRow = r === rows - 1 ? items.length - r * perRow : perRow;
      const availableW = BOARD_LOGICAL_COLS - 1.15;
      const stepX = countInThisRow <= 1 ? 1.15 : Math.min(1.18, availableW / (countInThisRow - 1));
      const x = Math.round((0.15 + c * stepX) * 100) / 100;
      const yOffset = rows > 1 ? r * Math.min(0.55, maxSpanY * 0.5) : 0;
      const y = Math.round(Math.min(BOARD_LOGICAL_ROWS - 0.85, baseY + yOffset) * 100) / 100;
      const pos: Position = { x, y };
      moves.push([items[idx].id, pos]);
      placedPos.set(items[idx].id, pos);
    }
  };

  // Adaptive vertical spacing if mid lane is empty
  if (mid.length === 0) {
    layoutRow(creatures, 0.25, 1.3);
    layoutRow(lands, 2.55, 1.0);
  } else {
    layoutRow(creatures, 0.14, 1.0);
    layoutRow(mid, 1.46, 0.95);
    layoutRow(lands, 2.76, 0.95);
  }

  // Reuse the exact representative selected above, even when a different
  // stack or an unstacked, counter-bearing token has the same name.
  for (const [hiddenId, repId] of hiddenByStack) {
    const pos = placedPos.get(repId);
    if (pos) moves.push([hiddenId, pos]);
  }

  return moves;
}
