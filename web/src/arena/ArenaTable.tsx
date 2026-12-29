import { useEffect, useImperativeHandle, useLayoutEffect, useMemo, useRef, useState, type Ref } from 'react';
import type {
  BotControlAction,
  BotSeatInfo,
  RulesAction,
  RulesStandingYield,
  RulesStateView,
  RulesTarget,
  Seat,
  TableView,
  VisibleObject,
} from '../protocol';
import { tableStore } from '../store/tableStore';
import { sfx } from '../engine/sfx';
import { ArenaContext, useBoard, type Board, type HoverTarget, type Panel } from './arenaContext';
import { autoOpponent, targetOf, targetSeat, toTarget, visibleCard, type Catalog, type Play } from './model';
import { camera } from './projection';
import { Observatory } from './Observatory';
import { useDecision } from './useDecision';
import { useImpact } from './useImpact';
import type { PreviewPayment } from './usePaymentChannel';
import { Battlefield, SeatTile, Zones } from './Pieces';
import { Ribbon, targetAnchor } from './Ribbon';
import { Panels } from './Panels';
import { Wires, type Wire } from './Wires';
import { Icon } from './Icons';

export const boardPreference = 'quadrille-table:rules-board';
const preference = 'quadrille-table:observatory:';

interface Props {
  view: TableView;
  rules: RulesStateView;
  catalog: Catalog;
  room: string;
  seat: Seat | null;
  sound: boolean;
  chat: boolean;
  bots: BotSeatInfo[];
  previewPayment: PreviewPayment;
  onAction: (action: RulesAction) => void;
  onDetails: (seat: Seat) => void;
  onStandingYield: (yieldMode: RulesStandingYield | null) => void;
  onHold: (hold: boolean) => void;
  onControlBot?: (seat: Seat, action: BotControlAction) => void;
  onChat: () => void;
  onInvite: () => void;
  onClassic: () => void;
  onLobby?: () => void;
  onLeave: () => void;
}

function useCamera(pitch: number) {
  const ref = useRef<HTMLElement>(null);
  const [size, setSize] = useState({ w: 1280, h: 900, px: 16 });
  useLayoutEffect(() => {
    const panel = ref.current!;
    const measure = () => {
      const w = panel.clientWidth || window.innerWidth,
        h = panel.clientHeight || window.innerHeight;
      const px = parseFloat(window.getComputedStyle(panel).fontSize) || 14;
      setSize((prev) => (prev.w === w && prev.h === h && prev.px === px ? prev : { w, h, px }));
    };
    const observer = new ResizeObserver(measure);
    observer.observe(panel);
    window.addEventListener('resize', measure);
    measure();
    return () => {
      observer.disconnect();
      window.removeEventListener('resize', measure);
    };
  }, []);
  const lens = useMemo(() => camera(size.w, size.h, size.px, pitch), [size, pitch]);
  return { ref, lens };
}

function wires(board: Board, hover: RulesTarget | null) {
  const { decision: d, view, rules, targets } = board;
  const prompt = rules.pending_prompt;
  const pairs: Wire[] = [];
  const add = (start: string, t: RulesTarget, tone: Wire[2]) => {
    const seat = targetSeat(view, t);
    pairs.push([
      start,
      targetAnchor(t),
      tone,
      t[0] === 'Stack_item' ? 'stackNav' : seat != null ? 'seat' + seat : undefined,
    ]);
  };
  for (const t of targets) add('spell', t, 'hot');
  if (hover && d.aiming(hover)) add('spell', hover, 'cool');
  if (prompt?.[0] === 'Declare_attackers') {
    for (const [attacker, defender] of d.fight.attacks) add('p' + attacker, ['Player', defender], 'hot');
    if (hover?.[0] === 'Player' && d.fight.selected != null) add('p' + d.fight.selected, hover, 'hot');
  } else {
    for (const { attacker, defender } of rules.combat.attackers)
      add('p' + attacker, ['Player', defender], 'hot');
  }
  if (prompt?.[0] === 'Declare_blockers') {
    for (const [blocker, attacker] of d.fight.blocks) add('p' + blocker, ['Permanent', attacker], 'cool');
    if (
      hover?.[0] === 'Permanent' &&
      d.fight.selected != null &&
      prompt[1].incoming_attackers.includes(hover[1]) !==
        prompt[1].incoming_attackers.includes(d.fight.selected)
    ) {
      add('p' + d.fight.selected, hover, 'cool');
    }
  } else
    for (const { blocker, attacker } of rules.combat.blockers)
      add('p' + blocker, ['Permanent', attacker], 'cool');
  return pairs;
}

// Only the wires need the pointer target. Keep it below the provider so moving
// between eligible cards doesn't invalidate every piece on the board.
function BoardWires({ ref }: { ref: Ref<Board['hoverTarget']> }) {
  const board = useBoard();
  const [hover, setHover] = useState<HoverTarget | null>(null);
  useImperativeHandle(ref, () => setHover, []);
  useLayoutEffect(() => {
    // An anchor can unmount without a pointerleave. Only committed wires
    // should fall back to the controller's seat or stack navigation.
    if (hover && (!hover.anchor.isConnected || hover.anchor.id !== targetAnchor(hover.target))) setHover(null);
  }, [board, hover]);
  return <Wires pairs={wires(board, hover?.target ?? null)} camera={board.camera} />;
}

export function ArenaTable(props: Props) {
  const { rules, seat, room, catalog, previewPayment, onAction, onDetails } = props;
  const [pitch, setPitch] = useState(() => {
    const stored = localStorage.getItem(preference + 'angle')?.trim();
    const angle = stored ? Number(stored) : 39;
    return Number.isFinite(angle) ? Math.min(52, Math.max(0, angle)) : 39;
  });
  const [flames, setFlames] = useState(() =>
    localStorage.getItem(preference + 'fire') == null
      ? !window.matchMedia('(prefers-reduced-motion: reduce)').matches
      : localStorage.getItem(preference + 'fire') === 'on',
  );
  const [pause, setPause] = useState(() => localStorage.getItem(preference + 'impact') !== 'off');
  const [pinned, setPinned] = useState<Seat | null>(null);
  const [panel, setPanel] = useState<Panel | null>(null);
  const [drawer, setDrawer] = useState<Seat | null>(null);
  const wireHover = useRef<Board['hoverTarget']>(null);
  const { ref, lens } = useCamera(pitch);
  const { impact, skip } = useImpact(props.view, rules, pause);
  const view = impact ?? props.view;
  const me = view.players.find((p) => p.seat === seat);
  const lower = me ?? view.players[0];
  const d = useDecision(rules, me, catalog, onAction, previewPayment);
  const focus = d.selectedTarget ?? (d.current ? targetOf(d.current) : null);
  const upper = autoOpponent(view, rules, lower.seat, impact ? null : pinned, focus);
  const prompt = rules.pending_prompt;
  const combat = prompt?.[0] === 'Declare_attackers' || prompt?.[0] === 'Declare_blockers';
  const targets = d.selectedTarget
    ? [d.selectedTarget]
    : d.current
      ? []
      : (view.stack[0]?.targets.map(toTarget) ?? []);
  const hoverTarget: Board['hoverTarget'] = (target) => {
    if (!target || d.intent.kind === 'target' || d.fight.selected != null) wireHover.current?.(target);
  };
  const close = () => {
    setPanel(null);
    setDrawer(null);
    tableStore.setHovered(null);
    hoverTarget(null);
  };
  const pin = (n: Seat | null) => {
    setPinned(n);
    close();
  };
  const inspect = (obj: VisibleObject) => {
    if (visibleCard(obj, catalog)) setPanel({ kind: 'inspect', id: obj.id });
  };
  const begin = (list: Play[]) => {
    close();
    if (pinned != null && !list.some((play) => targetSeat(view, targetOf(play)) === pinned))
      setPinned(null);
    d.begin(list);
  };
  const aim = (t: RulesTarget) => {
    pin(null);
    d.aim(t);
  };
  const useCard = (obj: VisibleObject) => {
    const id = obj.id;
    close();
    if (d.aiming(['Permanent', id])) return aim(['Permanent', id]);
    if (d.fighter(id)) return;
    const preview = d.payment?.preview;
    if (d.canAdjust && (preview?.tapped.includes(id) || preview?.spent.includes(id))) {
      const holds = d.payment?.payment.leave_open.slice(d.review?.reserve.length).map(([c]) => c);
      d.setExtra(holds ?? [], id);
      return;
    }
    const options = d.offered(id);
    if (options.length && d.intent.kind === 'idle') begin(options);
    else inspect(obj);
  };
  const board: Board = {
    view,
    rules,
    catalog,
    camera: lens,
    me,
    lower,
    upper,
    decision: d,
    replay: !!impact,
    targets,
    setPanel: (p) => {
      close();
      setPanel(p);
    },
    onDetails,
    inspect,
    useCard,
    begin,
    aim,
    pin,
    hoverTarget,
  };
  const pass = () => {
    close();
    onAction(['Pass', { standing_yield: null }]);
  };
  const state = impact
    ? 'impact'
    : combat
      ? 'combat'
      : d.review
        ? 'payment'
        : d.current
          ? 'target'
          : prompt
            ? 'priority'
            : 'waiting';
  const resetPitch = (value: number) => {
    setPitch(value);
    localStorage.setItem(preference + 'angle', String(value));
  };
  const toggleFire = () => {
    localStorage.setItem(preference + 'fire', flames ? 'off' : 'on');
    setFlames(!flames);
  };
  const togglePause = () => {
    localStorage.setItem(preference + 'impact', pause ? 'off' : 'on');
    setPause(!pause);
  };

  useEffect(() => {
    setDrawer(null);
    setPanel((prev) =>
      prev?.kind === 'spell' ||
      prev?.kind === 'mana' ||
      prev?.kind === 'targets' ||
      prev?.kind === 'moves' ||
      prompt?.[0] === 'Choose_options' ||
      prompt?.[0] === 'Opening_hand'
        ? null
        : prev,
    );
    if (prompt?.[0] === 'Declare_blockers') setPinned(null);
  }, [rules.decision_id, prompt?.[0]]);
  useEffect(() => () => tableStore.setHovered(null), []);
  useEffect(() => {
    const key = (e: KeyboardEvent) => {
      if (
        prompt?.[0] === 'Opening_hand' ||
        prompt?.[0] === 'Choose_options' ||
        e.defaultPrevented ||
        e.repeat ||
        e.metaKey ||
        e.ctrlKey ||
        e.altKey ||
        props.chat
      )
        return;
      if (
        (e.target as HTMLElement)?.closest('input,textarea,select,[contenteditable=true],dialog') ||
        document.querySelector('dialog[open],.modal-backdrop')
      )
        return;
      if (e.key === 'Escape') {
        if (panel || drawer != null) close();
        else if (combat) d.clearFight();
        else if (d.intent.kind !== 'idle') d.cancel();
        else setPinned(null);
      } else if (
        !panel &&
        d.intent.kind === 'idle' &&
        e.key === ' ' &&
        !(e.target as HTMLElement)?.closest('button')
      ) {
        e.preventDefault();
        if (impact) skip();
        else if (prompt?.[0] === 'Priority') pass();
      } else if (!panel && e.key.toLowerCase() === 'm') sfx.toggle();
    };
    window.addEventListener('keydown', key);
    return () => window.removeEventListener('keydown', key);
  });

  const menu = (
    <div className="table-options">
      <section>
        <h3>Playtest</h3>
        <div className="menu-options">
          <button onClick={props.onInvite}>Copy room link</button>
          {me && (
            <button onClick={() => board.setPanel({ kind: 'pile', seat: me.seat, pile: 'hand' })}>
              Hand · {me.hand_count}
            </button>
          )}
          <button onClick={() => sfx.toggle()}>Sound {props.sound ? 'on' : 'off'}</button>
          <button onClick={() => resetPitch(39)}>Reset tilt to 39°</button>
          <button onClick={toggleFire}>Flames {flames ? 'on' : 'off'}</button>
          <button onClick={togglePause}>Impact pause {pause ? '3s' : 'off'}</button>
        </div>
        <p>
          Hover or tap to inspect. Right-click a spell in hand to keep its colored mana available. Select a
          highlighted source during review to try another payment.
        </p>
      </section>
      {me && (
        <section>
          <h3>Priority</h3>
          <label>
            <input
              type="checkbox"
              checked={rules.my_hold_priority}
              onChange={(e) => props.onHold(e.target.checked)}
            />{' '}
            Hold priority
          </label>
          <label>
            Auto-pass
            <select
              value={rules.my_standing_yield?.[0] ?? 'Off'}
              onChange={(e) => {
                const value = e.target.value;
                if (
                  value === 'Until_my_turn' ||
                  value === 'Until_combat' ||
                  value === 'Wake_on_high_leverage'
                ) {
                  d.cancel();
                  props.onStandingYield([value]);
                  close();
                } else props.onStandingYield(null);
              }}
            >
              <option value="Off">Off</option>
              <option value="Until_my_turn">Until my turn</option>
              <option value="Until_combat">Until combat</option>
              <option value="Wake_on_high_leverage">Until a key decision</option>
            </select>
          </label>
        </section>
      )}
      <section>
        <h3>Players</h3>
        {view.players.map((p) => {
          const bot = props.bots.find((b) => b.seat === p.seat);
          return (
            <div key={p.seat} className="menu-player">
              <button
                onClick={() => {
                  close();
                  onDetails(p.seat);
                }}
              >
                {p.name}
              </button>
              <button onClick={() => setPanel({ kind: 'pile', seat: p.seat, pile: 'battlefield' })}>
                Battlefield · {p.battlefield.length}
              </button>
              {bot && props.onControlBot && (
                <button onClick={() => props.onControlBot?.(bot.seat, bot.paused ? ['Resume'] : ['Pause'])}>
                  {bot.paused ? 'Resume bot' : 'Pause bot'}
                </button>
              )}
            </div>
          );
        })}
      </section>
      <footer>
        <button onClick={props.onClassic}>Classic layout</button>
        {props.onLobby && (
          <button
            onClick={() => {
              if (window.confirm('End this game for everyone and return to the lobby?')) props.onLobby?.();
            }}
          >
            Return to lobby
          </button>
        )}
        <button onClick={props.onLeave}>Leave room</button>
      </footer>
    </div>
  );

  return (
    <ArenaContext.Provider value={board}>
      <div className="arena-shell">
        <nav className="arena-tools" aria-label="Table controls">
          <strong className="arena-wordmark">
            <Icon name="logo" />
            <span>Quadrille</span>
          </strong>
          <button className="room-link" onClick={props.onInvite} title="Copy room link">
            <Icon name="link" />
            <span>{room}</span>
          </button>
          <div className="scenery">
            <label className="angleControl">
              Tilt
              <input
                type="range"
                id="pitch"
                min="0"
                max="52"
                value={pitch}
                onChange={(e) => resetPitch(Number(e.target.value))}
                aria-label="Table tilt"
                aria-valuetext={pitch + ' degrees'}
                onDoubleClick={() => resetPitch(39)}
              />
              <output htmlFor="pitch" id="degrees">
                {pitch}°
              </output>
            </label>
            <button
              id="flameToggle"
              aria-label="Animate flames"
              title="Animate flames"
              aria-pressed={flames}
              onClick={toggleFire}
            >
              <Icon name="flame" />
              <span>Flames</span>
            </button>
            <button
              aria-pressed={pause}
              onClick={togglePause}
              aria-label="Three-second impact pause"
              title="Replay spells that affected you for three seconds"
            >
              <Icon name="clock" />
              <span>Impact </span>
              {pause ? '3s' : 'Off'}
            </button>
          </div>
          {rules.my_standing_yield && <button onClick={() => props.onStandingYield(null)}>Stop yield</button>}
          <button onClick={props.onChat} aria-expanded={props.chat} aria-label="Log and chat">
            <Icon name="chat" />
            <span>Log & chat</span>
          </button>
          <button onClick={() => board.setPanel({ kind: 'menu' })} aria-label="Table settings">
            <Icon name="menu" />
          </button>
        </nav>
        <section
          id="arena"
          ref={ref}
          data-step={state}
          data-fighting={combat || rules.combat.attackers.length > 0 ? true : undefined}
          aria-label="Commander battlefield"
          onClick={(e) => {
            if (e.target === e.currentTarget) setDrawer(null);
          }}
        >
          <Observatory camera={lens} animate={flames} />
          <Battlefield />
          <div id="roster" aria-label="Opponents">
            {view.players
              .filter((p) => p.seat !== lower.seat)
              .map((p) => (
                <SeatTile key={p.seat} player={p} bot={props.bots.find((b) => b.seat === p.seat)} />
              ))}
          </div>
          <div id="you">
            <SeatTile player={lower} />
          </div>
          {[upper, lower].map(
            (p) =>
              p && (
                <Zones
                  key={p.seat}
                  player={p}
                  mine={p === lower}
                  open={drawer === p.seat}
                  onToggle={() => setDrawer(drawer === p.seat ? null : p.seat)}
                />
              ),
          )}
          {pinned != null && !impact && (
            <button id="pin" onClick={() => pin(null)}>
              <Icon name="left" />
              Back to action
            </button>
          )}
          <div id="stackNav">
            {view.stack.length > 0 && (
              <button className="stackCount" onClick={() => board.setPanel({ kind: 'stack' })}>
                <Icon name="cards" /> Stack · {view.stack.length}
              </button>
            )}
            {d.hold && !combat && lens.W <= 515 && (
              <button
                className="watching"
                onClick={() => d.toggleHold(d.holdId!)}
                aria-label="Clear mana hold"
              >
                <Icon name="shield" /> Release
              </button>
            )}
          </div>
          <Ribbon skip={skip} pass={pass} />
          <BoardWires key={`${rules.decision_id}:${prompt?.[0]}`} ref={wireHover} />
          <Panels panel={panel} menu={menu} />
        </section>
      </div>
    </ArenaContext.Provider>
  );
}
