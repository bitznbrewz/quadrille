import { useLayoutEffect, useRef, useState, type ReactNode } from 'react';
import { canHoverCard } from '../components/CardTile';
import { objectStatusLabels } from '../components/RulesStatus';
import { LibraryTop } from '../components/LibraryTop';
import { tableStore, useLifePopups, type HoverState } from '../store/tableStore';
import {
  activeFace,
  faceImageUrl,
  resolveCard,
  type VisibleStackItem,
  type BotSeatInfo,
  type CardRef,
  type PlayerView,
  type VisibleObject,
  type RulesTarget,
} from '../protocol';
import { Icon, Mana } from './Icons';
import { leader, manaColors, sameTarget, visibleCard } from './model';
import { fanStyle, handStyle, planeStyle, rowStyle, type ArenaStyle } from './projection';
import { useBoard } from './arenaContext';

export function Picture({
  card,
  index = 0,
  portrait = false,
  fallback,
}: {
  card: CardRef | null;
  index?: number;
  portrait?: boolean;
  fallback?: string;
}) {
  const face = card && activeFace(card, index);
  const url = portrait ? (face?.art_crop_uri ?? faceImageUrl(face, 'small')) : faceImageUrl(face, 'normal');
  const [failed, setFailed] = useState<string | null>(null);
  const label = face?.name ?? fallback ?? 'Face down';
  return url && failed !== url ? (
    <img
      key={url}
      src={url}
      alt={label}
      draggable={false}
      referrerPolicy="no-referrer"
      onError={() => setFailed(url)}
    />
  ) : (
    <span className="fallback">
      <Icon name="logo" />
      <b>{portrait ? label[0] : label}</b>
    </span>
  );
}

export function useHover(card: CardRef | null, obj?: VisibleObject) {
  const ref = useRef<HoverState | null>(null);
  function clear() {
    if (ref.current && ref.current === tableStore.getHovered()) tableStore.setHovered(null);
    ref.current = null;
  }
  useLayoutEffect(() => clear, [card, obj?.id, obj?.active_face]);
  return {
    onPointerEnter: (e: React.PointerEvent) => {
      if (card && canHoverCard(e)) {
        ref.current = { card, activeFace: obj?.active_face ?? 0, obj, anchorX: e.clientX };
        tableStore.setHovered(ref.current);
      }
    },
    onPointerLeave: clear,
  };
}

export function SeatTile({ player, bot }: { player: PlayerView; bot?: BotSeatInfo }) {
  const {
    view,
    catalog,
    me,
    upper,
    lower,
    decision: d,
    rules,
    pin,
    aim,
    onDetails,
    hoverTarget,
    replay,
  } = useBoard();
  const n = player.seat;
  const meta = rules.players_meta.find((m) => m.seat === n);
  const readiness = rules.seats_readiness.find((p) => p.seat === n);
  const commandName = readiness?.commander_name;
  const lifeChanges = useLifePopups().filter((p) => p.seat === n);
  const delta = lifeChanges.reduce((total, p) => total + p.delta, 0);
  const commander = leader(view, catalog, player, commandName);
  const hovering = useHover(commander);
  const priority = !replay && rules.awaiting_seat === n;
  const dead = meta?.alive === false;
  const tag = dead ? '' : priority ? 'Priority' : view.active_player === n ? 'Turn' : '';
  const targeting = d.aiming(['Player', n]);
  const showTargets = player.battlefield.some((o) => d.aiming(['Permanent', o.id]));
  // Keep a player's permanents reachable even when the portrait is itself a target.
  const focusFirst = targeting && showTargets && upper?.seat !== n && lower.seat !== n;
  const targetHint = focusFirst ? 'View battlefield' : targeting ? 'Target player' : '';
  const defending =
    d.fight.selected != null &&
    rules.pending_prompt?.[0] === 'Declare_attackers' &&
    rules.pending_prompt[1].legal_defenders.includes(n);
  const isBot = bot != null || readiness?.is_bot;
  const title = me?.seat === n ? 'You' : isBot ? player.name.replace(/ \([^)]+\)$/, '') : player.name;
  const nickname = commandName?.split(',')[0] ?? commander?.name.split(',')[0] ?? 'Commander';
  const label = dead
    ? 'Eliminated'
    : isBot && (nickname === title || nickname.startsWith(title + ' '))
      ? bot
        ? bot.persona[0] + ' bot'
        : 'Bot'
      : nickname;
  const open = meta?.open_mana_sources ?? 0;
  return (
    <button
      type="button"
      id={'seat' + n}
      className={`seat ${upper?.seat === n ? 'isFocus' : ''} ${targeting || defending ? 'eligible' : ''} ${dead ? 'out' : ''}`}
      aria-label={`${title} · ${label} · ${player.life} life · ${player.hand_count} in hand · ${open} open sources${priority ? ' · priority' : ''}${targetHint ? ' · ' + targetHint : ''}`}
      aria-pressed={upper?.seat === n}
      title={`${player.name} · ${targetHint || commandName || label}`}
      {...hovering}
      onPointerEnter={(e) => {
        if (focusFirst) return;
        if (targeting || defending) hoverTarget({ target: ['Player', n], anchor: e.currentTarget });
        else hovering.onPointerEnter(e);
      }}
      onPointerLeave={() => {
        hoverTarget(null);
        hovering.onPointerLeave();
      }}
      onContextMenu={(e) => {
        e.preventDefault();
        hovering.onPointerLeave();
        onDetails(n);
      }}
      onClick={() => {
        hovering.onPointerLeave();
        if (focusFirst) return pin(n);
        if (targeting) return aim(['Player', n]);
        if (d.defender(n)) return;
        if (lower.seat === n || upper?.seat === n) onDetails(n);
        else pin(n);
      }}
    >
      <span className="portrait">
        <Picture card={commander} portrait fallback={player.name} />
        <span className="life">{dead ? '×' : player.life}</span>
        {delta !== 0 && (
          <span key={lifeChanges.at(-1)?.id} className={'life-delta' + (delta > 0 ? ' gained' : '')}>
            {delta > 0 ? '+' : ''}
            {delta}
          </span>
        )}
      </span>
      <span className="seat-info">
        <span className="player">{title}</span>
        <span className="cmd">{label}</span>
        <span className="stats">
          <Icon name="hand" />
          {player.hand_count}
          <Icon name="drop" />
          {open}
        </span>
      </span>
      {tag && <span className={'prio ' + (priority ? '' : 'warm')}>{tag.toUpperCase()}</span>}
      {showTargets && (
        <span className={targeting ? 'seat-aim hint' : 'seat-aim'}>
          {focusFirst ? 'View' : targeting ? 'Target' : '◎'}
        </span>
      )}
    </button>
  );
}

export function CardButton({
  obj,
  handStyle,
  children,
}: {
  obj: VisibleObject;
  handStyle?: ArenaStyle;
  children?: ReactNode;
}) {
  const { catalog, decision: d, rules, view, targets, hoverTarget, useCard, inspect } = useBoard();
  const id = obj.id,
    card = visibleCard(obj, catalog),
    face = card && activeFace(card, obj.active_face);
  const hover = useHover(card, obj);
  const touch = useRef(false);
  const prompt = rules.pending_prompt;
  const threat = prompt?.[0] === 'Declare_blockers' && prompt[1].incoming_attackers.includes(id);
  const defended = threat && [...d.fight.blocks.values()].includes(id);
  const pay = d.payment?.preview;
  const paying = pay?.tapped.includes(id) || pay?.spent.includes(id);
  const assignment = d.fight.attacks.get(id);
  const assignedPlayer = assignment != null ? view.players.find((p) => p.seat === assignment) : null;
  const assignedName =
    assignedPlayer && rules.seats_readiness.find((p) => p.seat === assignment)?.is_bot
      ? assignedPlayer.name.replace(/ \([^)]+\)$/, '')
      : assignedPlayer?.name;
  const chosen = paying || d.fight.selected === id || d.fight.attacks.has(id) || d.fight.blocks.has(id);
  const t: RulesTarget = ['Permanent', id];
  const target = d.aiming(t);
  const eligible =
    target ||
    threat ||
    (prompt?.[0] === 'Declare_attackers' && prompt[1].eligible_attackers.includes(id)) ||
    (prompt?.[0] === 'Declare_blockers' && prompt[1].eligible_blockers.includes(id));
  const victim = targets.some((other) => sameTarget(other, t));
  const can = d.offered(id).length > 0 && d.intent.kind === 'idle';
  const held = id === d.holdId,
    raised = id === d.current?.kind[1].card_id;
  const flags = [
    'piece',
    obj.tapped && 'tapped',
    threat && (defended ? 'defended' : 'attacker'),
    chosen && 'selected',
    victim && 'victim',
    eligible && 'eligible',
    can && (handStyle ? 'canCast' : 'usable'),
    held && 'reserved',
    raised && handStyle && 'heldUp',
  ]
    .filter(Boolean)
    .join(' ');
  const pt =
    !handStyle && card?.power != null && card.toughness != null ? `${card.power}/${card.toughness}` : '';
  const counters = Object.entries(obj.counters);
  const status = objectStatusLabels(obj.rules_status);
  const label = [
    obj.face_down && 'Face down',
    face?.name,
    pt,
    obj.tapped && 'tapped',
    paying && 'paying',
    victim && 'target',
    eligible && 'eligible',
    can && 'playable',
    held && 'keeping mana',
    assignedName && 'attacking ' + assignedName,
    ...status,
    ...counters.map(([key, count]) => count + ' ' + key),
  ]
    .filter(Boolean)
    .join(' · ');
  return (
    <button
      className={flags}
      type="button"
      id={(handStyle ? 'hand-card-' : 'p') + id}
      aria-label={label}
      style={handStyle}
      onPointerEnter={(e) => {
        hover.onPointerEnter(e);
        if (eligible) hoverTarget({ target: t, anchor: e.currentTarget });
      }}
      onPointerLeave={() => {
        hover.onPointerLeave();
        hoverTarget(null);
      }}
      onPointerDown={(e) => {
        touch.current = e.pointerType === 'touch' || e.pointerType === 'pen';
      }}
      onContextMenu={(e) => {
        e.preventDefault();
        hover.onPointerLeave();
        if (handStyle && d.canHold(id)) d.toggleHold(id);
        else inspect(obj);
      }}
      onClick={(e) => {
        hover.onPointerLeave();
        hoverTarget(null);
        if (touch.current && e.detail !== 0 && card && !eligible && !paying) inspect(obj);
        else useCard(obj);
      }}
    >
      <span className="face">
        <Picture card={obj.face_down ? null : card} index={obj.active_face} />
      </span>
      {pt && <span className="pt">{pt}</span>}
      {held && (
        <span className="heldBadge">
          <Icon name="shield" />
        </span>
      )}
      {paying && (
        <span className="chosen">
          <Icon name="tick" />
        </span>
      )}
      {!handStyle && counters.length > 0 && (
        <span className="plus">
          {counters[0][0] === '+1/+1' ? '+' : ''}
          {counters[0][1]}
          {counters.length > 1 ? '…' : ''}
        </span>
      )}
      {!handStyle && obj.is_commander && (
        <span className="insignia">
          <Icon name="logo" />
        </span>
      )}
      {assignedName && <b className="assigned">{assignedName}</b>}
      {threat && (
        <span className="attackBadge">
          <Icon name={defended ? 'shield' : 'swords'} />
        </span>
      )}
      {can && !handStyle && !chosen && <span className="useDot" />}
      {status.length > 0 && !handStyle && <span className="arena-status">{status[0]}</span>}
      {children}
    </button>
  );
}

// Spells being targeted sit beside the upper battlefield, apart from permanents.
function StackCard({ item }: { item: VisibleStackItem }) {
  const { catalog, decision: d, setPanel, aim, hoverTarget } = useBoard();
  const card = resolveCard(item, catalog);
  const hover = useHover(card);
  const t: RulesTarget = ['Stack_item', item.id];
  const legal = d.aiming(t);
  return (
    <button
      id={'stack-card-' + item.id}
      className={'piece in-flight ' + (legal ? 'eligible' : 'victim')}
      aria-label={item.label + ' · On stack' + (legal ? ' · eligible' : ' · target')}
      onPointerEnter={(e) => {
        hover.onPointerEnter(e);
        if (legal) hoverTarget({ target: t, anchor: e.currentTarget });
      }}
      onPointerLeave={() => {
        hover.onPointerLeave();
        hoverTarget(null);
      }}
      onClick={() => {
        hover.onPointerLeave();
        hoverTarget(null);
        if (legal) aim(t);
        else if (card) setPanel({ kind: 'stack-card', id: item.id });
        else setPanel({ kind: 'stack' });
      }}
    >
      <span className="face">
        <Picture card={card} fallback={item.label} />
      </span>
      <span className="stack-label">On stack</span>
    </button>
  );
}

function FieldRow({ player, mine, land }: { player: PlayerView; mine: boolean; land: boolean }) {
  const { camera, catalog, view, decision: d, targets } = useBoard();
  const spells =
    mine || land
      ? []
      : view.stack.filter(
          (s) => d.aiming(['Stack_item', s.id]) || targets.some((t) => sameTarget(t, ['Stack_item', s.id])),
        );
  const cards = player.battlefield.filter((o) => Boolean(visibleCard(o, catalog)?.is_land) === land);
  const weights = [...cards.map((o) => (o.tapped ? 1.39344 : 1)), ...spells.map(() => 1.14)];
  return (
    <div
      id={(mine ? 'my' : 'op') + (land ? 'Lands' : 'Field')}
      className={land ? 'row' : 'row battle'}
      aria-label={player.name + (land ? ' lands' : ' permanents')}
      style={rowStyle(camera, land, mine, weights)}
    >
      {cards.map((obj) => (
        <CardButton key={obj.id} obj={obj} />
      ))}
      {spells.map((item) => (
        <StackCard key={item.id} item={item} />
      ))}
    </div>
  );
}

export function Battlefield() {
  const { camera, decision: d, lower, upper, me, setPanel } = useBoard();
  const count = Math.min(12, upper?.hand_count ?? 0);
  const hand = me?.hand ?? [];
  return (
    <>
      <div id="opHand" aria-hidden="true">
        {Array.from({ length: count }, (_, i) => {
          const q = i - (count - 1) / 2;
          return (
            <span
              className="cardback"
              key={i}
              style={{ '--r': -q * 7 + 'deg', '--y': -q * q * 0.12 + 'em' } as ArenaStyle}
            >
              <Icon name="logo" />
            </span>
          );
        })}
      </div>
      <div id="tablePlane" style={planeStyle(camera)}>
        {upper && (
          <>
            <FieldRow player={upper} land mine={false} />
            <FieldRow player={upper} mine={false} land={false} />
          </>
        )}
        <FieldRow player={lower} land={false} mine />
        <FieldRow player={lower} land mine />
      </div>
      {me && (
        <>
          <div id="hand" className="row" aria-label="Your hand" style={handStyle(camera, hand.length)}>
            {hand.map((obj, i) => (
              <CardButton obj={obj} key={obj.id} handStyle={fanStyle(i, hand.length)} />
            ))}
          </div>
          <div id="handCount">
            {d.hold && d.holdId != null ? (
              <button className="kept" onClick={() => d.toggleHold(d.holdId!)} aria-label="Release mana hold">
                <span className="label">Keeping</span>
                <Mana pips={manaColors(d.hold)} />
                <span>Release</span>
              </button>
            ) : (
              <button
                className="handNumber"
                onClick={() => setPanel({ kind: 'pile', seat: me.seat, pile: 'hand' })}
              >
                <span className="label">Hand</span>
                <span className="qty">
                  <Icon name="hand" /> {hand.length}
                </span>
              </button>
            )}
          </div>
        </>
      )}
    </>
  );
}

export function Zones({
  player,
  mine,
  open,
  onToggle,
}: {
  player: PlayerView;
  mine: boolean;
  open: boolean;
  onToggle: () => void;
}) {
  const { decision: d, me, view, rules, catalog, setPanel, begin, camera } = useBoard();
  const isSelf = me?.seat === player.seat;
  const top =
    (isSelf && view.library_view?.seat === me?.seat ? view.library_view?.cards[0]?.card : undefined) ??
    player.revealed_library_top;
  const id = rules.playable_library_top_id;
  const choices =
    isSelf && id != null && view.castable_ids.includes(id) && rules.playable_card_ids.includes(id)
      ? d.offered(id)
      : [];
  const play = choices.length
    ? {
        label:
          choices.length > 1
            ? 'Choose play'
            : choices[0].kind[0] === 'Play_land'
              ? 'Play land'
              : 'Review spell',
        description: choices[0].description,
        onPlay: () => begin(choices),
      }
    : undefined;
  const groups = [
    ['grave', 'Graveyard', 'graveyard'],
    ['out', 'Exile', 'exile'],
    ['logo', 'Command', 'command'],
  ] as const;
  const canPlay = groups.some(([, , key]) => player[key].some((o) => d.offered(o.id).length > 0));
  return (
    <div className={'drawer' + (open ? ' open' : '')} id={mine ? 'myZones' : 'opZones'}>
      <button
        className={'tab' + (canPlay || play ? ' ready' : '')}
        aria-expanded={open}
        aria-label={`${player.name} · Library ${player.library_count}, graveyard ${player.graveyard.length}, exile ${player.exile.length}, command ${player.command.length}`}
        onClick={onToggle}
      >
        <Icon name={open ? 'right' : 'left'} />
        <span>
          <Icon name="deck" />
          {player.library_count}
        </span>
        {groups.slice(0, 2).map(([icon, title, key]) => (
          <span key={key} title={title}>
            <Icon name={icon} />
            {player[key].length}
          </span>
        ))}
      </button>
      {top && (
        <div className="arena-library">
          <LibraryTop card={top} player={player} isSelf={isSelf} compact={camera.W < 900} play={play} />
        </div>
      )}
      <div className="shelf">
        {!top && (
          <span className="pile">
            <span className="pile-image cardback">
              <Icon name="deck" />
            </span>
            <small>Library · {player.library_count}</small>
          </span>
        )}
        {groups.map(([icon, title, key]) => {
          const objects = player[key];
          return (
            <button
              key={key}
              className={'pile' + (objects.some((o) => d.offered(o.id).length) ? ' ready' : '')}
              onClick={() => setPanel({ kind: 'pile', seat: player.seat, pile: key })}
            >
              <span className="pile-image">
                {objects[0] ? (
                  <Picture
                    card={objects[0].face_down ? null : visibleCard(objects[0], catalog)}
                    index={objects[0].active_face}
                  />
                ) : (
                  <Icon name={icon} />
                )}
              </span>
              <small>
                {title} · {objects.length}
              </small>
            </button>
          );
        })}
      </div>
    </div>
  );
}
