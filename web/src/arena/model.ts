import {
  activeFace,
  resolveCard,
  type CardRef,
  type ManaColor,
  type PlayerView,
  type RulesLegalChoice,
  type RulesStateView,
  type RulesTarget,
  type Seat,
  type TableView,
  type Target,
  type VisibleObject,
} from '../protocol';

export type Catalog = ReadonlyMap<number, CardRef>;
export type Play = RulesLegalChoice & { kind: Exclude<RulesLegalChoice['kind'], ['Pass']> };
export function plays(rules: RulesStateView) {
  const prompt = rules.pending_prompt;
  return prompt?.[0] === 'Priority'
    ? prompt[1].choices.filter((choice): choice is Play => choice.kind[0] !== 'Pass')
    : [];
}

export function targetOf(play: Play): RulesTarget | null {
  return play.kind[0] === 'Cast_spell' ? play.kind[1].target : null;
}

export function toTarget(t: Target): RulesTarget {
  return t[0] === 'Object' ? ['Permanent', t[1]] : t;
}

export function sameTarget(a: RulesTarget | null, b: RulesTarget) {
  return a?.[0] === b[0] && a[1] === b[1];
}

// Keep different modes, faces and costs separate. Ask for a battlefield
// target only after an unambiguous play has been selected.
export function groupPlays(list: Play[]): Play[][] {
  const groups = new Map<string, Play[]>();
  for (const p of list) {
    const k = p.kind;
    const key =
      k[0] === 'Cast_spell' && k[1].target
        ? JSON.stringify([
            k[0],
            k[1].card_id,
            k[1].card_name,
            k[1].from_command_zone,
            k[1].effective_mana_value,
          ])
        : String(p.index);
    const arr = groups.get(key) ?? [];
    arr.push(p);
    groups.set(key, arr);
  }
  return [...groups.values()];
}

export function manaColors(card?: CardRef | null): ManaColor[] {
  const cost = card && (activeFace(card, 0).mana_cost || card.mana_cost);
  if (!cost) return [];
  // Hybrid and Phyrexian costs have choices of their own. Only reserve
  // unambiguous colored pips. Some generated card refs use compact "1UU".
  const matches = cost.includes('{')
    ? [...cost.matchAll(/\{([WUBRG])\}/g)].map((m) => m[1])
    : (cost.match(/[WUBRG]/g) ?? []);
  return matches as ManaColor[];
}

export function visibleCard(obj: VisibleObject, catalog: Catalog) {
  // Face-down controls the tabletop art. Only the viewer's current projection
  // can grant inspection by including a card or catalog reference.
  return resolveCard(obj, catalog);
}

export function findObject(view: TableView, id: number) {
  for (const p of view.players) {
    const obj =
      p.battlefield.find((o) => o.id === id) ??
      p.hand.find((o) => o.id === id) ??
      p.command.find((o) => o.id === id) ??
      p.graveyard.find((o) => o.id === id) ??
      p.exile.find((o) => o.id === id);
    if (obj) return obj;
  }
}

export function targetSeat(view: TableView, target?: RulesTarget | null) {
  if (!target) return;
  switch (target[0]) {
    case 'Player':
      return target[1];
    case 'Permanent':
      return findObject(view, target[1])?.controller;
    case 'Stack_item':
      return view.stack.find((s) => s.id === target[1])?.controller;
  }
}

export function targetName(view: TableView, catalog: Catalog, t: RulesTarget) {
  switch (t[0]) {
    case 'Player':
      return view.players.find((p) => p.seat === t[1])?.name ?? `Seat ${t[1] + 1}`;
    case 'Permanent': {
      const obj = findObject(view, t[1]);
      return obj ? (visibleCard(obj, catalog)?.name ?? 'Face-down card') : `Permanent #${t[1]}`;
    }
    case 'Stack_item':
      return view.stack.find((s) => s.id === t[1])?.label ?? 'Stack item';
  }
}

export function autoOpponent(
  view: TableView,
  rules: RulesStateView,
  lower: Seat,
  pinned: Seat | null,
  aim: RulesTarget | null,
) {
  const others = view.players.filter((p) => p.seat !== lower);
  const pin = others.find((p) => p.seat === pinned);
  if (pin) return pin;
  const top = view.stack[0];
  const prompt = rules.pending_prompt;
  const incoming =
    prompt?.[0] === 'Declare_blockers'
      ? prompt[1].incoming_attackers[0]
      : rules.combat.attackers.find((a) => a.defender === lower)?.attacker;
  const seats = [
    targetSeat(view, aim),
    incoming != null ? findObject(view, incoming)?.controller : null,
    top?.controller,
    top?.targets.length ? targetSeat(view, toTarget(top.targets[0])) : null,
    rules.awaiting_seat,
    view.active_player,
  ];
  const living = others.filter((p) => rules.players_meta.find((m) => m.seat === p.seat)?.alive !== false);
  for (const seat of seats) {
    const p = living.find((p) => p.seat === seat);
    if (p) return p;
  }
  return living[0] ?? others[0];
}

export function leader(view: TableView, catalog: Catalog, player: PlayerView, commander?: string | null) {
  const obj = view.players
    .flatMap((p) => [...p.command, ...p.battlefield, ...p.graveyard, ...p.exile, ...p.hand])
    .find((o) => o.owner === player.seat && o.is_commander && !o.face_down);
  if (obj) return visibleCard(obj, catalog);
  // Prefer the original art when the commander is on the stack.
  if (commander)
    for (const item of view.stack) {
      const card = resolveCard(item, catalog);
      if (card?.name === commander) return card;
    }
  return null;
}

export type Fight = {
  selected: number | null;
  attacks: Map<number, Seat>;
  blocks: Map<number, number>;
};
export const emptyFight: Fight = { selected: null, attacks: new Map(), blocks: new Map() };

export function assignAttacker(f: Fight, seat: Seat): Fight {
  if (f.selected === null) return f;
  const attacks = new Map(f.attacks);
  attacks.set(f.selected, seat);
  return { ...f, selected: null, attacks };
}

// When blocking, either the attacking creature or a blocker can be selected
// first. Each blocker has one attacker. Multiple blockers can share one.
export function selectFighter(f: Fight, id: number, prompt: RulesStateView['pending_prompt']): Fight | null {
  if (prompt?.[0] === 'Declare_attackers' && prompt[1].eligible_attackers.includes(id)) {
    const attacks = new Map(f.attacks);
    if (attacks.delete(id)) return { ...f, attacks, selected: null };
    return { ...f, selected: f.selected === id ? null : id };
  }
  if (prompt?.[0] !== 'Declare_blockers') return null;
  const { incoming_attackers, eligible_blockers } = prompt[1];
  const incoming = incoming_attackers.includes(id);
  if (!incoming && !eligible_blockers.includes(id)) return null;
  const blocks = new Map(f.blocks);
  if (f.selected != null && incoming !== incoming_attackers.includes(f.selected)) {
    blocks.set(incoming ? f.selected : id, incoming ? id : f.selected);
    return { ...f, selected: null, blocks };
  }
  if (!incoming && blocks.delete(id)) return { ...f, selected: null, blocks };
  return { ...f, selected: f.selected === id ? null : id };
}

export function threatensViewer(view: TableView) {
  const top = view.stack[0];
  if (view.viewer[0] !== 'Seat' || !top) return false;
  const seat = view.viewer[1];
  if (top.controller === seat) return false;
  return top.targets.some((t) => targetSeat(view, toTarget(t)) === seat);
}
