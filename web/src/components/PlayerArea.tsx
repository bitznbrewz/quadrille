import React, { useEffect, useMemo, useRef, useState } from 'react';
import {
  BotControlAction,
  BotSeatInfo,
  CardRef,
  Command,
  PlayerView,
  RulesPlayerMeta,
  Seat,
  VisibleObject,
  cmd,
  formatStandingYield,
  resolveCard,
} from '../protocol';
import {
  tableStore,
  useDragMeta,
  useLifePopups,
  useTableUi,
} from '../store/tableStore';
import { computeAutoLaneMoves, computeAutoStackGroups } from '../engine/autoLanes';
import { startCardPointerGesture } from '../engine/usePointerDrag';
import { sfx } from '../engine/sfx';
import { RulesStatusChip } from './RulesStatus';
import { BoardSurface } from './BoardSurface';
import { ContextMenuTarget } from './ContextMenu';

const SEAT_ACCENTS = ['#d4a64e', '#4ec29b', '#4f8de0', '#d64536', '#a884c8', '#c89b6e'];
const CMDR_TICKS = Array.from({ length: 21 }, (_, i) => i);

type BasicLandPip = 'W' | 'U' | 'B' | 'R' | 'G' | 'A';

function basicLandPip(name: string): BasicLandPip {
  const lower = name.toLowerCase();
  if (lower.includes('plains')) return 'W';
  if (lower.includes('island')) return 'U';
  if (lower.includes('swamp')) return 'B';
  if (lower.includes('mountain')) return 'R';
  if (lower.includes('forest')) return 'G';
  return 'A';
}

interface CollapsedLandGroup {
  key: string;
  name: string;
  tapped: boolean;
  count: number;
  pip: BasicLandPip;
  rep: VisibleObject;
  repCard: CardRef;
  memberIds: number[];
}

const CommandStatus = ({ player }: { player: PlayerView }) => (
  <>
    {player.commander_casts.map((c) => (
      <span
        key={c.commander_name}
        className="counter-chip static-chip"
        title={`${c.commander_name} · ${c.count} command zone casts · tax +${c.count * 2}`}
      >
        {player.commander_casts.length > 1 ? c.commander_name.split(',')[0] : 'Tax'} +{c.count * 2}
      </span>
    ))}
    {player.emblems?.map((text, index) => (
      <span key={index} className="counter-chip static-chip" title={text} aria-label={text}>
        Emblem
      </span>
    ))}
  </>
);

const CmdrDamageTrack: React.FC<{
  maxDamage: number;
  onClick: () => void;
}> = ({ maxDamage, onClick }) => {
  const clamped = Math.max(0, Math.min(21, maxDamage));
  const isWarn = maxDamage >= 15;
  return (
    <button
      type="button"
      className={`cmdr-track-btn ${isWarn ? 'is-warn' : ''}`}
      onClick={onClick}
      title={`Commander damage (max ${maxDamage}/21) — click for details & player counters`}
    >
      <span className="cmdr-track-label">
        CD <b>{maxDamage}</b>/21
      </span>
      <span className="cmdr-ticks-21" aria-hidden="true">
        {CMDR_TICKS.map((idx) => (
          <span
            key={idx}
            className={`cmdr-tick ${idx < clamped ? 'is-filled' : ''} ${idx >= 14 && idx < clamped ? 'is-danger' : ''}`}
          />
        ))}
      </span>
    </button>
  );
};

export interface PlayerAreaProps {
  player: PlayerView;
  allPlayers: PlayerView[];
  catalog: ReadonlyMap<number, CardRef>;
  botInfo?: BotSeatInfo;
  isSelf: boolean;
  isActiveTurn: boolean;
  hasPriority: boolean;
  mySeat: Seat | null;
  isRulesActive?: boolean;
  libraryTop?: CardRef;
  rulesPlayerMeta?: RulesPlayerMeta;
  playableCardIds?: ReadonlySet<number>;
  playableCardLabels?: ReadonlyMap<number, string>;
  attackingIds?: ReadonlySet<number>;
  blockingIds?: ReadonlySet<number>;
  legalTargetObjectIds?: ReadonlySet<number>;
  selectedTargetObjectId?: number | null;
  isLegalTargetPlayer?: boolean;
  isSelectedTargetPlayer?: boolean;
  onRulesCardClick?: (obj: VisibleObject, card: CardRef | null, isPlayable: boolean) => void;
  pendingPickMode: 'none' | 'attach' | 'arrow' | 'rules-target';
  turnEpoch?: number;
  compactPiles?: boolean;
  compactMode?: 'portrait' | 'wide';
  switcherCount?: number;
  switcherActiveIndex?: number;
  switcherOpen?: boolean;
  switcherAlert?: boolean;
  switcherTargets?: number;
  switcherPinned?: boolean;
  onTogglePin?: () => void;
  switcherFallbackAnchors?: string;
  onToggleSwitcher?: () => void;
  hideFocusButton?: boolean;
  onCommand: (c: Command) => number;
  canControlBot?: boolean;
  onControlBot?: (seat: Seat, action: BotControlAction) => void;
  onOpenContextMenu: (e: React.MouseEvent, target: ContextMenuTarget) => void;
  onOpenPile: (seat: Seat, pile: 'graveyard' | 'exile' | 'command') => void;
  onOpenPlayerDetails: (seat: Seat) => void;
  onPickTargetObject: (objectId: number) => void;
  onPickTargetPlayer: (seat: Seat) => void;
}

export const PlayerArea: React.FC<PlayerAreaProps> = React.memo(
  ({
    player,
    allPlayers,
    catalog,
    botInfo,
    isSelf,
    isActiveTurn,
    hasPriority,
    mySeat,
    isRulesActive = false,
    libraryTop,
    rulesPlayerMeta,
    playableCardIds,
    playableCardLabels,
    attackingIds,
    blockingIds,
    legalTargetObjectIds,
    selectedTargetObjectId = null,
    isLegalTargetPlayer = false,
    isSelectedTargetPlayer = false,
    onRulesCardClick,
    pendingPickMode,
    turnEpoch = 0,
    compactPiles = false,
    compactMode,
    switcherCount = 0,
    switcherActiveIndex = 0,
    switcherOpen = false,
    switcherAlert = false,
    switcherTargets = 0,
    switcherPinned = false,
    onTogglePin,
    switcherFallbackAnchors,
    onToggleSwitcher,
    hideFocusButton = false,
    onCommand,
    canControlBot = false,
    onControlBot,
    onOpenContextMenu,
    onOpenPile,
    onOpenPlayerDetails,
    onPickTargetObject,
    onPickTargetPlayer,
  }) => {
    const canAct = mySeat !== null;
    const drag = useDragMeta();
    const popups = useLifePopups();
    const ui = useTableUi();
    const cmdClickTimerRef = useRef<number | null>(null);
    const [overflowPos, setOverflowPos] = useState<{ top: number; right: number } | null>(null);
    const overflowBtnRef = useRef<HTMLButtonElement | null>(null);

    useEffect(() => {
      return () => {
        if (cmdClickTimerRef.current !== null) {
          clearTimeout(cmdClickTimerRef.current);
          cmdClickTimerRef.current = null;
        }
      };
    }, []);

    useEffect(() => {
      if (!overflowPos) return;
      const closeOnOutside = (e: PointerEvent) => {
        if (
          e.target instanceof Element &&
          (e.target.closest('.compact-opp-overflow-popover') ||
            e.target.closest('.compact-opp-overflow-btn'))
        ) {
          return;
        }
        setOverflowPos(null);
      };
      const closeOnKey = (e: KeyboardEvent) => {
        if (e.key === 'Escape') setOverflowPos(null);
      };
      window.addEventListener('pointerdown', closeOnOutside, true);
      window.addEventListener('keydown', closeOnKey);
      return () => {
        window.removeEventListener('pointerdown', closeOnOutside, true);
        window.removeEventListener('keydown', closeOnKey);
      };
    }, [overflowPos]);

    useEffect(() => {
      setOverflowPos(null);
    }, [player.seat, compactMode]);

    const seatPopups = useMemo(
      () => popups.filter((p) => p.seat === player.seat),
      [popups, player.seat],
    );

    const autoPassLabel =
      player.auto_pass[0] === 'Off'
        ? null
        : player.auto_pass[0] === 'Until_stack_changes'
          ? 'AP: Stack'
          : player.auto_pass[0] === 'Until_end_of_turn'
            ? 'AP: EoT'
            : 'AP: Next';

    const maxCmdrDmg = player.commander_damage.reduce((m, e) => Math.max(m, e.damage), 0);
    const counterEntries = Object.entries(player.counters);
    const accentColor = SEAT_ACCENTS[player.seat % SEAT_ACCENTS.length];
    const seatNumberLabel = String(player.seat + 1).padStart(2, '0');

    // Breakthrough 6P Opponent Land Strip: collapse basic opponent lands into single-line chips
    // Gated on autoStackIdentical so Stress Mode's "Unstacked (All 240)" mounts all 240 DOM cards.
    const { hiddenBasicLandIds, collapsedLandGroups } = useMemo(() => {
      const hidden = new Set<number>();
      const groups: CollapsedLandGroup[] = [];
      if (isSelf || !ui.autoStackIdentical) {
        return { hiddenBasicLandIds: hidden, collapsedLandGroups: groups };
      }

      const bfIds = new Set<number>();
      const hostsWithKids = new Set<number>();
      for (const o of player.battlefield) bfIds.add(o.id);
      for (const o of player.battlefield) {
        if (o.attached_to !== null && bfIds.has(o.attached_to)) {
          hostsWithKids.add(o.attached_to);
        }
      }

      const map = new Map<string, CollapsedLandGroup>();
      for (const o of player.battlefield) {
        const c = resolveCard(o, catalog);
        if (!c) continue;
        const tl = c.type_line.toLowerCase();
        const isCollapsibleBasic =
          c.is_land &&
          tl.includes('basic') &&
          !o.face_down &&
          !o.is_commander &&
          !o.prepared_spell &&
          !o.rules_status &&
          !o.does_not_untap &&
          !legalTargetObjectIds?.has(o.id) &&
          o.attached_to === null &&
          !hostsWithKids.has(o.id) &&
          o.note.trim().length === 0 &&
          Object.keys(o.counters).length === 0;
        if (!isCollapsibleBasic) continue;

        hidden.add(o.id);
        const key = `${c.name}::${o.tapped ? 'T' : 'U'}`;
        const qty = o.stack_count ?? 1;
        const existing = map.get(key);
        if (existing) {
          existing.count += qty;
          existing.memberIds.push(o.id);
        } else {
          map.set(key, {
            key,
            name: c.name,
            tapped: o.tapped,
            count: qty,
            pip: basicLandPip(c.name),
            rep: o,
            repCard: c,
            memberIds: [o.id],
          });
        }
      }

      const list = Array.from(map.values()).sort(
        (a, b) => a.name.localeCompare(b.name) || Number(a.tapped) - Number(b.tapped),
      );
      return { hiddenBasicLandIds: hidden, collapsedLandGroups: list };
    }, [isSelf, ui.autoStackIdentical, player.battlefield, catalog, legalTargetObjectIds]);

    const areaClasses = ['player-area'];
    if (isSelf) areaClasses.push('is-self');
    if (isActiveTurn) areaClasses.push('is-active-turn');
    if (hasPriority) areaClasses.push('has-priority');
    if (rulesPlayerMeta && !rulesPlayerMeta.alive) areaClasses.push('is-eliminated');
    if (compactMode) areaClasses.push('is-compact', `is-compact-${compactMode}`);

    const toggleOverflowPopover = (e: React.MouseEvent) => {
      e.stopPropagation();
      if (overflowPos) {
        setOverflowPos(null);
        return;
      }
      const rect = overflowBtnRef.current?.getBoundingClientRect();
      if (rect) {
        setOverflowPos({
          top: Math.min(window.innerHeight - 180, rect.bottom + 4),
          right: Math.max(6, window.innerWidth - rect.right),
        });
      } else {
        setOverflowPos({ top: 64, right: 8 });
      }
    };

    const isTargetingThisPlayer =
      pendingPickMode === 'arrow' || (pendingPickMode === 'rules-target' && isLegalTargetPlayer);

    const topGy = player.graveyard[0];
    const topGyCard = resolveCard(topGy, catalog);
    const topExile = player.exile[player.exile.length - 1];
    const topExileCard = resolveCard(topExile, catalog);
    const commandTitle = player.command.map((obj) => resolveCard(obj, catalog)?.name)
      .filter(Boolean).join(' & ') || 'Command Zone';
    const firstCmdr = player.command.length === 1 ? player.command[0] : undefined;
    const firstCmdrCard = resolveCard(firstCmdr, catalog);
    const playableCmdr =
      isRulesActive && isSelf && playableCardIds
        ? player.command.find((c) => playableCardIds.has(c.id)) ?? null
        : null;
    const playableCmdrCard = resolveCard(playableCmdr, catalog);
    const activeManaPool = (rulesPlayerMeta?.mana_pool ?? []).filter(([, amt]) => amt > 0);

    const handleTidyBoard = () => {
      if (!canAct || player.battlefield.length === 0) return;
      const { hiddenByStack } = computeAutoStackGroups(
        player.battlefield,
        catalog,
        player.seat,
        ui.autoStackIdentical,
        ui.expandedStacks,
      );
      const moves = computeAutoLaneMoves(player.battlefield, catalog, {
        stackedHiddenIds: hiddenByStack,
      });
      if (moves.length === 0) return;
      const seq = onCommand(cmd.movePositions(moves));
      tableStore.setOptimisticPositions(moves, seq);
      sfx.drop();
    };

    const renderCompactHeader = () => {
      if (isSelf) {
        return (
          <div className="compact-header-row is-self-row">
            <div className="compact-header-left">
              <span className="seat-pip" style={{ background: accentColor }} />
              <span className="compact-self-label">You</span>
              {isSelectedTargetPlayer && <span className="tag target-picked">✓ TGT</span>}
              {!isSelectedTargetPlayer && isLegalTargetPlayer && (
                <span className="tag target-legal">TARGET</span>
              )}
              {isActiveTurn && <span className="tag turn">Turn</span>}
              <span
                className={`compact-life-val ${player.life <= 10 ? 'low' : ''} ${player.life <= 0 ? 'danger' : ''}`}
                onClick={(e) => {
                  if (!canAct || isRulesActive) return;
                  e.stopPropagation();
                  const str = window.prompt(`Set ${player.name}'s life total:`, String(player.life));
                  if (str !== null) {
                    const n = parseInt(str, 10);
                    if (!Number.isNaN(n)) onCommand(cmd.setLife(player.seat, n));
                  }
                }}
                title={isRulesActive ? 'Life total' : 'Tap to set life total'}
              >
                {player.life}
                {seatPopups.map((p) => (
                  <span
                    key={p.id}
                    className={`life-float-popup ${p.delta > 0 ? 'heal' : 'dmg'}`}
                  >
                    {p.delta > 0 ? `+${p.delta}` : p.delta}
                  </span>
                ))}
              </span>
              {rulesPlayerMeta && (
                <span
                  className="compact-stat-pill mana"
                  title={`Untapped mana sources: ${rulesPlayerMeta.open_mana_sources}`}
                >
                  ◇{rulesPlayerMeta.open_mana_sources}
                  {activeManaPool.length > 0 && (
                    <span className="mana-pool-inline">
                      ({activeManaPool.map(([c, n]) => `${n}${c}`).join('')})
                    </span>
                  )}
                </span>
              )}
              <RulesStatusChip player={player} compact onOpen={onOpenPlayerDetails} />
              {(compactMode === 'wide' || maxCmdrDmg > 0) && (
                <button
                  type="button"
                  className={`compact-stat-btn ${maxCmdrDmg >= 15 ? 'warn-chip' : ''}`}
                  onClick={(e) => {
                    e.stopPropagation();
                    onOpenPlayerDetails(player.seat);
                  }}
                  title={`Commander damage (max ${maxCmdrDmg}/21)`}
                >
                  {compactMode === 'wide' ? `CD ${maxCmdrDmg}` : `⚔${maxCmdrDmg}`}
                </button>
              )}
            </div>

            <div className="compact-header-right header-pile-chips" onClick={(e) => e.stopPropagation()}>
              <button
                type="button"
                className={`zone-chip-btn ${!isRulesActive && drag?.activeDropZone === `library:${player.seat}` ? 'drop-hover' : ''}`}
                data-drop-zone={isRulesActive ? undefined : `library:${player.seat}`}
                onClick={(e) => {
                  if (!canAct || isRulesActive) return;
                  // Compact (phone / foldable): this chip sits right above the hand strip, so a
                  // stray thumb must never draw. Open the library menu (Draw 1 is its first item).
                  onOpenContextMenu(e, { kind: 'library', seat: player.seat, isSelf: true });
                }}
                onContextMenu={(e) => {
                  e.preventDefault();
                  if (!isRulesActive) {
                    onOpenContextMenu(e, { kind: 'library', seat: player.seat, isSelf: true });
                  }
                }}
                title={`Library (${player.library_count} cards) · tap for Draw / Search`}
              >
                Lib {player.library_count}
              </button>
              <button
                type="button"
                className={`zone-chip-btn ${
                  isRulesActive && player.graveyard.some((o) => playableCardIds?.has(o.id))
                    ? 'is-playable'
                    : ''
                } ${!isRulesActive && drag?.activeDropZone === `graveyard:${player.seat}` ? 'drop-hover' : ''}`}
                data-drop-zone={isRulesActive ? undefined : `graveyard:${player.seat}`}
                onClick={() => onOpenPile(player.seat, 'graveyard')}
              >
                GY {player.graveyard.length}
              </button>
              <button
                type="button"
                className={`zone-chip-btn ${
                  isRulesActive && player.exile.some((o) => playableCardIds?.has(o.id))
                    ? 'is-playable'
                    : ''
                } ${!isRulesActive && drag?.activeDropZone === `exile:${player.seat}` ? 'drop-hover' : ''}`}
                data-drop-zone={isRulesActive ? undefined : `exile:${player.seat}`}
                onClick={() => onOpenPile(player.seat, 'exile')}
              >
                Ex {player.exile.length}
              </button>
              <button
                type="button"
                className={`zone-chip-btn cmd-chip ${playableCmdr ? 'is-playable' : ''} ${
                  !isRulesActive && drag?.activeDropZone === `command:${player.seat}` ? 'drop-hover' : ''
                }`}
                data-drop-zone={isRulesActive ? undefined : `command:${player.seat}`}
                onClick={() => {
                  if (isRulesActive && playableCmdr && player.command.length === 1) {
                    onRulesCardClick?.(playableCmdr, playableCmdrCard, true);
                    return;
                  }
                  onOpenPile(player.seat, 'command');
                }}
                title={commandTitle}
              >
                {playableCmdr ? '✦ Cmd' : `Cmd ${player.command.length}`}
              </button>
            </div>
          </div>
        );
      }

      // Compact Opponent Header (Portrait or Wide)
      const isPortrait = compactMode === 'portrait';
      const showSwitcher = isPortrait && switcherCount > 1 && Boolean(onToggleSwitcher);

      return (
        <div className="compact-header-row is-opp-row">
          <div className="compact-header-left">
            {showSwitcher ? (
              <button
                type="button"
                className={`compact-opp-switch-trigger ${switcherOpen ? 'is-open' : ''}`}
                onClick={(e) => {
                  if (isTargetingThisPlayer) return;
                  e.stopPropagation();
                  onToggleSwitcher?.();
                }}
                title="Switch opponent"
              >
                <span className="compact-switch-caret">{switcherOpen ? '▴' : '▾'}</span>
                <span className="seat-pip" style={{ background: accentColor }} />
                <span className="compact-opp-name">{player.name}</span>
                {switcherPinned && <span className="compact-pin-dot" title="Pinned">📌</span>}
              </button>
            ) : (
              <span className="compact-opp-id">
                {!isPortrait && <span className="seat-index">{seatNumberLabel}</span>}
                <span className="seat-pip" style={{ background: accentColor }} />
                <span className="compact-opp-name" title={player.name}>
                  {player.name}
                </span>
              </span>
            )}
            {isSelectedTargetPlayer && <span className="tag target-picked">✓ TGT</span>}
            {!isSelectedTargetPlayer && isLegalTargetPlayer && (
              <span className="tag target-legal">TARGET</span>
            )}
            {isActiveTurn && !isSelectedTargetPlayer && !isLegalTargetPlayer && (
              <span className="tag turn">Turn</span>
            )}
            {botInfo?.status.includes('Thinking') && (
              <span className="tag bot-thinking">…</span>
            )}
          </div>

          <div className="compact-header-stats" onClick={(e) => e.stopPropagation()}>
            <span
              className={`compact-life-val ${player.life <= 10 ? 'low' : ''} ${player.life <= 0 ? 'danger' : ''}`}
              onClick={() => {
                if (!canAct || isRulesActive) return;
                const str = window.prompt(`Set ${player.name}'s life total:`, String(player.life));
                if (str !== null) {
                  const n = parseInt(str, 10);
                  if (!Number.isNaN(n)) onCommand(cmd.setLife(player.seat, n));
                }
              }}
              title={isRulesActive ? 'Life total' : 'Tap to set life total'}
            >
              {player.life}
              {seatPopups.map((p) => (
                <span
                  key={p.id}
                  className={`life-float-popup ${p.delta > 0 ? 'heal' : 'dmg'}`}
                >
                  {p.delta > 0 ? `+${p.delta}` : p.delta}
                </span>
              ))}
            </span>
            <span className="compact-stat-pill" title="Cards in hand">
              ✋{player.hand_count}
            </span>
            {rulesPlayerMeta && (
              <span
                className="compact-stat-pill mana"
                title={`Untapped mana sources: ${rulesPlayerMeta.open_mana_sources}`}
              >
                ◇{rulesPlayerMeta.open_mana_sources}
              </span>
            )}
            <RulesStatusChip player={player} compact onOpen={onOpenPlayerDetails} />
            <button
              type="button"
              className={`compact-stat-btn ${maxCmdrDmg >= 15 ? 'warn-chip' : ''}`}
              onClick={() => onOpenPlayerDetails(player.seat)}
              title={`Commander damage (max ${maxCmdrDmg}/21)`}
            >
              ⚔{maxCmdrDmg}
            </button>

            {!isPortrait && (
              <span className="header-pile-chips">
                <button
                  type="button"
                  className={`zone-chip-btn ${!isRulesActive && drag?.activeDropZone === `library:${player.seat}` ? 'drop-hover' : ''}`}
                  data-drop-zone={isRulesActive ? undefined : `library:${player.seat}`}
                  title={`Library (${player.library_count})`}
                >
                  Lib {player.library_count}
                </button>
                <button
                  type="button"
                  className={`zone-chip-btn ${player.graveyard.length > 0 ? 'has-cards' : ''} ${
                    !isRulesActive && drag?.activeDropZone === `graveyard:${player.seat}` ? 'drop-hover' : ''
                  }`}
                  data-drop-zone={isRulesActive ? undefined : `graveyard:${player.seat}`}
                  onClick={() => onOpenPile(player.seat, 'graveyard')}
                >
                  GY {player.graveyard.length}
                </button>
                <button
                  type="button"
                  className={`zone-chip-btn ${player.exile.length > 0 ? 'has-cards' : ''} ${
                    !isRulesActive && drag?.activeDropZone === `exile:${player.seat}` ? 'drop-hover' : ''
                  }`}
                  data-drop-zone={isRulesActive ? undefined : `exile:${player.seat}`}
                  onClick={() => onOpenPile(player.seat, 'exile')}
                >
                  Ex {player.exile.length}
                </button>
                <button
                  type="button"
                  className={`zone-chip-btn cmd-chip ${player.command.length > 0 ? 'has-cards' : ''} ${
                    !isRulesActive && drag?.activeDropZone === `command:${player.seat}` ? 'drop-hover' : ''
                  }`}
                  data-drop-zone={isRulesActive ? undefined : `command:${player.seat}`}
                  onClick={() => onOpenPile(player.seat, 'command')}
                >
                  Cmd {player.command.length}
                </button>
              </span>
            )}

            <button
              ref={overflowBtnRef}
              type="button"
              className={`compact-opp-overflow-btn ${overflowPos ? 'is-open' : ''}`}
              onClick={toggleOverflowPopover}
              title="Zones & opponent actions"
              aria-label="Opponent zones and actions"
            >
              ⋯
            </button>

            {showSwitcher && (
              <button
                type="button"
                className={`compact-opp-dots-btn ${switcherAlert || switcherTargets > 0 ? 'has-alert' : ''} ${
                  switcherOpen ? 'is-open' : ''
                }`}
                data-arrow-anchor={switcherFallbackAnchors || undefined}
                onClick={(e) => {
                  e.stopPropagation();
                  onToggleSwitcher?.();
                }}
                title="Switch opponent"
                aria-label={
                  `Switch opponent, ${switcherCount - 1} more` +
                  (switcherTargets ? `, ${switcherTargets} legal ${switcherTargets === 1 ? 'target' : 'targets'} on other boards` : '')
                }
                aria-expanded={switcherOpen}
              >
                {switcherTargets > 0 ? (
                  <span aria-hidden="true">⌖ {switcherTargets}</span>
                ) : (
                  <span className="compact-seat-dots" aria-hidden="true">
                    {Array.from({ length: switcherCount }, (_, idx) => (
                      <span
                        key={idx}
                        className={`compact-seat-dot ${idx === switcherActiveIndex ? 'is-active' : ''}`}
                      />
                    ))}
                  </span>
                )}
                {!switcherTargets && <span className="compact-opp-plus">+{switcherCount - 1}</span>}
              </button>
            )}
          </div>
        </div>
      );
    };

    const renderLandStrip = (overlayMode: boolean) =>
      !isSelf && collapsedLandGroups.length > 0 ? (
        <div className={`opp-land-strip ${overlayMode ? 'is-compact-overlay' : ''}`}>
          {collapsedLandGroups.map((g) => (
            <span
              key={g.key}
              className={`opp-land-chip ${g.tapped ? 'is-tapped' : ''}`}
              data-arrow-anchor={g.memberIds.map((id) => `obj:${id}`).join(' ')}
              title={`${g.name} ×${g.count}${g.tapped ? ' (tapped)' : ''} — click to Focus, right-click for actions`}
              onPointerEnter={(e) => {
                if (e.pointerType === 'touch' || tableStore.getDrag()) return;
                tableStore.setHovered({
                  card: g.repCard,
                  activeFace: g.rep.active_face,
                  obj: g.rep,
                  anchorX: e.clientX,
                });
              }}
              onPointerLeave={() => {
                const cur = tableStore.getHovered();
                if (cur && cur.obj?.id === g.rep.id) {
                  tableStore.setHovered(null);
                }
              }}
              onClick={() => {
                if (pendingPickMode !== 'none') {
                  onPickTargetObject(g.rep.id);
                } else {
                  tableStore.setFocusedOpponent(player.seat);
                }
              }}
              onContextMenu={(e) => {
                e.preventDefault();
                e.stopPropagation();
                onOpenContextMenu(e, { kind: 'object', obj: g.rep });
              }}
            >
              <span className={`land-pip pip-${g.pip}`} />
              <span>
                {g.name}
                {g.count > 1 ? ` ×${g.count}` : ''}
              </span>
            </span>
          ))}
        </div>
      ) : null;

    const renderRevealedStrip = (overlayMode: boolean) =>
      !isSelf && player.revealed_hand_cards.length > 0 ? (
        <div className={`revealed-strip ${overlayMode ? 'is-compact-overlay' : ''}`}>
          <strong>Revealed:</strong>
          {player.revealed_hand_cards.map((c, idx) => (
            <span
              key={`${c.name}-${idx}`}
              className="counter-chip"
              onPointerEnter={(e) => {
                if (tableStore.getDrag()) return;
                tableStore.setHovered({ card: c, activeFace: 0, anchorX: e.clientX });
              }}
              onPointerLeave={() => tableStore.setHovered(null)}
            >
              {c.name}
            </span>
          ))}
        </div>
      ) : null;

    return (
      <div className={areaClasses.join(' ')}>
        <div
          className={`player-header ${!isSelf ? 'is-opp-header' : ''} ${
            compactMode ? 'is-compact-header' : ''
          } ${
            pendingPickMode === 'arrow' || (pendingPickMode === 'rules-target' && isLegalTargetPlayer)
              ? 'pick-target'
              : ''
          } ${isLegalTargetPlayer ? 'rules-target-player-legal' : ''} ${
            isSelectedTargetPlayer ? 'rules-target-player-selected' : ''
          }`}
          data-arrow-anchor={`player:${player.seat}`}
          onClick={() => {
            if (
              pendingPickMode === 'arrow' ||
              (pendingPickMode === 'rules-target' && isLegalTargetPlayer)
            ) {
              onPickTargetPlayer(player.seat);
            }
          }}
        >
          {compactMode ? (
            renderCompactHeader()
          ) : isSelf ? (
            <>
              <div className="player-name">
                <span className="seat-index">{seatNumberLabel}</span>
                <span className="seat-pip" style={{ background: accentColor }} />
                <span className="player-name-text">{player.name}</span>
                {isSelectedTargetPlayer && <span className="tag target-picked">✓ TARGET</span>}
                {!isSelectedTargetPlayer && isLegalTargetPlayer && (
                  <span className="tag target-legal">TARGET</span>
                )}
                <span className="tag self">You</span>
                {isActiveTurn && <span className="tag turn">Turn</span>}
                {hasPriority && <span className="tag prio">Priority</span>}
                {rulesPlayerMeta && !rulesPlayerMeta.alive && (
                  <span className="tag eliminated">Eliminated</span>
                )}
                {rulesPlayerMeta?.standing_yield && (
                  <span className="tag autopass" title="Active standing yield">
                    Yield: {formatStandingYield(rulesPlayerMeta.standing_yield)}
                  </span>
                )}
                {!isRulesActive && autoPassLabel && <span className="tag autopass">{autoPassLabel}</span>}
              </div>

              <div className="life-dial" onClick={(e) => e.stopPropagation()}>
                {canAct && !isRulesActive && (
                  <>
                    <button
                      className="life-btn"
                      title="-5 life"
                      onClick={() => onCommand(cmd.adjustLife(player.seat, -5))}
                    >
                      -5
                    </button>
                    <button
                      className="life-btn"
                      title="-1 life"
                      onClick={() => onCommand(cmd.adjustLife(player.seat, -1))}
                    >
                      −
                    </button>
                  </>
                )}
                <span
                  className={`life-val ${player.life <= 10 ? 'low' : ''} ${player.life <= 0 ? 'danger' : ''} ${isRulesActive ? 'is-locked' : ''}`}
                  title={isRulesActive ? 'Life total (tracked by CR rules engine)' : 'Click to set exact life total'}
                  onClick={() => {
                    if (!canAct || isRulesActive) return;
                    const str = window.prompt(`Set ${player.name}'s life total:`, String(player.life));
                    if (str !== null) {
                      const n = parseInt(str, 10);
                      if (!Number.isNaN(n)) onCommand(cmd.setLife(player.seat, n));
                    }
                  }}
                >
                  {player.life}
                </span>
                {canAct && !isRulesActive && (
                  <>
                    <button
                      className="life-btn"
                      title="+1 life"
                      onClick={() => onCommand(cmd.adjustLife(player.seat, 1))}
                    >
                      +
                    </button>
                    <button
                      className="life-btn"
                      title="+5 life"
                      onClick={() => onCommand(cmd.adjustLife(player.seat, 5))}
                    >
                      +5
                    </button>
                  </>
                )}
                {seatPopups.map((p) => (
                  <span
                    key={p.id}
                    className={`life-float-popup ${p.delta > 0 ? 'heal' : 'dmg'}`}
                  >
                    {p.delta > 0 ? `+${p.delta}` : p.delta}
                  </span>
                ))}
              </div>

              <div className="player-counters" onClick={(e) => e.stopPropagation()}>
                {rulesPlayerMeta && (
                  <span
                    className="counter-chip static-chip mana-chip"
                    title={`Untapped mana sources: ${rulesPlayerMeta.open_mana_sources}${
                      activeManaPool.length > 0
                        ? ` · Floating: ${activeManaPool.map(([c, n]) => `${n}${c}`).join(' ')}`
                        : ''
                    }`}
                  >
                    ◇ {rulesPlayerMeta.open_mana_sources}
                    {activeManaPool.length > 0 && (
                      <span className="mana-pool-inline">
                        {' '}
                        ({activeManaPool.map(([c, n]) => `${n}${c}`).join('')})
                      </span>
                    )}
                  </span>
                )}
                {compactPiles ? (
                  <button
                    className={`counter-chip ${maxCmdrDmg >= 15 ? 'warn-chip' : ''}`}
                    onClick={() => onOpenPlayerDetails(player.seat)}
                    title="Commander damage & player counters"
                  >
                    CD {maxCmdrDmg}/21
                  </button>
                ) : (
                  <CmdrDamageTrack
                    maxDamage={maxCmdrDmg}
                    onClick={() => onOpenPlayerDetails(player.seat)}
                  />
                )}
                {counterEntries.map(([k, v]) => (
                  <button
                    key={k}
                    className="counter-chip"
                    onClick={() => onOpenPlayerDetails(player.seat)}
                  >
                    {k}: {v}
                  </button>
                ))}
                <RulesStatusChip player={player} onOpen={onOpenPlayerDetails} />
                <CommandStatus player={player} />
                {compactPiles && (
                  <span className="header-pile-chips">
                    <button
                      type="button"
                      className={`zone-chip-btn ${!isRulesActive && drag?.activeDropZone === `library:${player.seat}` ? 'drop-hover' : ''}`}
                      data-drop-zone={isRulesActive ? undefined : `library:${player.seat}`}
                      onClick={() => {
                        if (canAct && !isRulesActive) {
                          sfx.draw();
                          onCommand(cmd.draw(player.seat, 1));
                        }
                      }}
                      onContextMenu={(e) => {
                        e.preventDefault();
                        if (!isRulesActive) {
                          onOpenContextMenu(e, { kind: 'library', seat: player.seat, isSelf: true });
                        }
                      }}
                      title={`Library (${player.library_count} cards)`}
                    >
                      Lib {player.library_count}
                    </button>
                    <button
                      type="button"
                      className={`zone-chip-btn ${
                        isRulesActive && player.graveyard.some((o) => playableCardIds?.has(o.id))
                          ? 'is-playable'
                          : ''
                      } ${!isRulesActive && drag?.activeDropZone === `graveyard:${player.seat}` ? 'drop-hover' : ''}`}
                      data-drop-zone={isRulesActive ? undefined : `graveyard:${player.seat}`}
                      onClick={() => onOpenPile(player.seat, 'graveyard')}
                    >
                      GY {player.graveyard.length}
                    </button>
                    <button
                      type="button"
                      className={`zone-chip-btn ${
                        isRulesActive && player.exile.some((o) => playableCardIds?.has(o.id))
                          ? 'is-playable'
                          : ''
                      } ${!isRulesActive && drag?.activeDropZone === `exile:${player.seat}` ? 'drop-hover' : ''}`}
                      data-drop-zone={isRulesActive ? undefined : `exile:${player.seat}`}
                      onClick={() => onOpenPile(player.seat, 'exile')}
                    >
                      Ex {player.exile.length}
                    </button>
                    <button
                      type="button"
                      className={`zone-chip-btn cmd-chip ${playableCmdr ? 'is-playable' : ''} ${
                        !isRulesActive && drag?.activeDropZone === `command:${player.seat}` ? 'drop-hover' : ''
                      }`}
                      data-drop-zone={isRulesActive ? undefined : `command:${player.seat}`}
                      onClick={() => {
                        if (isRulesActive && playableCmdr && player.command.length === 1) {
                          onRulesCardClick?.(playableCmdr, playableCmdrCard, true);
                          return;
                        }
                        onOpenPile(player.seat, 'command');
                      }}
                      title={commandTitle}
                    >
                      {playableCmdr ? '✦ Cast Cmd' : `Cmd ${player.command.length}`}
                    </button>
                  </span>
                )}
              </div>

              <div className="player-header-actions" onClick={(e) => e.stopPropagation()}>
                {canAct && (
                  <>
                    {!isRulesActive && (
                      <button
                        className="mini-hud-btn"
                        onClick={handleTidyBoard}
                        title="Auto-Lanes: organize creatures, artifacts/enchantments, and lands cleanly"
                      >
                        ✦ Tidy Board
                      </button>
                    )}
                    <button
                      className={`mini-hud-btn ${ui.autoStackIdentical ? 'active' : ''}`}
                      onClick={() => tableStore.setAutoStackIdentical(!ui.autoStackIdentical)}
                      title="Auto-group identical untapped tokens & basic lands with ×N badge"
                    >
                      ×N Stack
                    </button>
                  </>
                )}
              </div>
            </>
          ) : (
            <>
              <div className="opp-header-row-top">
                <div className="player-name opp-player-name">
                  <span className="seat-index">{seatNumberLabel}</span>
                  <span className="seat-pip" style={{ background: accentColor }} />
                  <span className="player-name-text" title={player.name}>
                    {player.name}
                  </span>
                  {isSelectedTargetPlayer && <span className="tag target-picked">✓ TARGET</span>}
                  {!isSelectedTargetPlayer && isLegalTargetPlayer && (
                    <span className="tag target-legal">TARGET</span>
                  )}
                  {isActiveTurn && <span className="tag turn">Turn</span>}
                  {hasPriority && <span className="tag prio">Priority</span>}
                  {botInfo?.status.includes('Thinking') && (
                    <span className="tag bot-thinking">Thinking…</span>
                  )}
                  {botInfo?.status.includes('fallback') && (
                    <span className="tag bot-fallback" title={botInfo.status}>
                      Fallback
                    </span>
                  )}
                  {botInfo?.paused && <span className="tag bot-paused">Paused</span>}
                  {rulesPlayerMeta && !rulesPlayerMeta.alive && (
                    <span className="tag eliminated">Eliminated</span>
                  )}
                </div>

                <div className="life-dial" onClick={(e) => e.stopPropagation()}>
                  {canAct && !isRulesActive && (
                    <>
                      <button
                        className="life-btn"
                        title="-5 life"
                        onClick={() => onCommand(cmd.adjustLife(player.seat, -5))}
                      >
                        -5
                      </button>
                      <button
                        className="life-btn"
                        title="-1 life"
                        onClick={() => onCommand(cmd.adjustLife(player.seat, -1))}
                      >
                        −
                      </button>
                    </>
                  )}
                  <span
                    className={`life-val ${player.life <= 10 ? 'low' : ''} ${player.life <= 0 ? 'danger' : ''} ${isRulesActive ? 'is-locked' : ''}`}
                    title={isRulesActive ? 'Life total (tracked by CR rules engine)' : 'Click to set exact life total'}
                    onClick={() => {
                      if (!canAct || isRulesActive) return;
                      const str = window.prompt(`Set ${player.name}'s life total:`, String(player.life));
                      if (str !== null) {
                        const n = parseInt(str, 10);
                        if (!Number.isNaN(n)) onCommand(cmd.setLife(player.seat, n));
                      }
                    }}
                  >
                    {player.life}
                  </span>
                  {canAct && !isRulesActive && (
                    <>
                      <button
                        className="life-btn"
                        title="+1 life"
                        onClick={() => onCommand(cmd.adjustLife(player.seat, 1))}
                      >
                        +
                      </button>
                      <button
                        className="life-btn"
                        title="+5 life"
                        onClick={() => onCommand(cmd.adjustLife(player.seat, 5))}
                      >
                        +5
                      </button>
                    </>
                  )}
                  {seatPopups.map((p) => (
                    <span
                      key={p.id}
                      className={`life-float-popup ${p.delta > 0 ? 'heal' : 'dmg'}`}
                    >
                      {p.delta > 0 ? `+${p.delta}` : p.delta}
                    </span>
                  ))}
                </div>
              </div>

              <div className="opp-header-row-sub">
                <div className="player-counters" onClick={(e) => e.stopPropagation()}>
                  {rulesPlayerMeta && (
                    <span
                      className="counter-chip static-chip mana-chip"
                      title={`Untapped mana sources: ${rulesPlayerMeta.open_mana_sources}${
                        activeManaPool.length > 0
                          ? ` · Floating: ${activeManaPool.map(([c, n]) => `${n}${c}`).join(' ')}`
                          : ''
                      }`}
                    >
                      ◇ {rulesPlayerMeta.open_mana_sources}
                      {activeManaPool.length > 0 && (
                        <span className="mana-pool-inline">
                          {' '}
                          ({activeManaPool.map(([c, n]) => `${n}${c}`).join('')})
                        </span>
                      )}
                    </span>
                  )}
                  <button
                    className={`counter-chip ${maxCmdrDmg >= 15 ? 'warn-chip' : ''}`}
                    onClick={() => onOpenPlayerDetails(player.seat)}
                    title="Commander damage & player counters"
                  >
                    CD{maxCmdrDmg > 0 ? ` ${maxCmdrDmg}` : ''}
                  </button>
                  <span className="counter-chip static-chip" title="Cards in hand">
                    ✋ {player.hand_count}
                  </span>
                  {counterEntries.map(([k, v]) => (
                    <button
                      key={k}
                      className="counter-chip"
                      onClick={() => onOpenPlayerDetails(player.seat)}
                    >
                      {k}: {v}
                    </button>
                  ))}
                  <RulesStatusChip player={player} onOpen={onOpenPlayerDetails} />
                  <CommandStatus player={player} />
                  {botInfo && (
                    <span
                      className={`tag bot opp-bot-tag ${botInfo.paused ? 'paused' : ''}`}
                      title={`${botInfo.deck_name} · ${botInfo.persona[0]} · ${botInfo.status}`}
                    >
                      {botInfo.engine[0] === 'Sparky_llm' ? 'Sparky' : 'Bot'}
                    </span>
                  )}
                  {botInfo && canControlBot && onControlBot && (
                    <span className="bot-controls" onClick={(e) => e.stopPropagation()}>
                      <button
                        className="bot-ctrl-btn"
                        title={botInfo.paused ? 'Resume bot' : 'Pause bot'}
                        onClick={() =>
                          onControlBot(player.seat, botInfo.paused ? ['Resume'] : ['Pause'])
                        }
                      >
                        {botInfo.paused ? '▶' : '⏸'}
                      </button>
                      {!isRulesActive && (
                        <button
                          className="bot-ctrl-btn danger"
                          title="Disconnect bot from this seat"
                          onClick={() => onControlBot(player.seat, ['Remove'])}
                        >
                          ✕
                        </button>
                      )}
                    </span>
                  )}
                </div>

                <div className="player-header-actions opp-pile-actions" onClick={(e) => e.stopPropagation()}>
                  <button
                    type="button"
                    className={`zone-chip-btn ${!isRulesActive && drag?.activeDropZone === `library:${player.seat}` ? 'drop-hover' : ''}`}
                    data-drop-zone={isRulesActive ? undefined : `library:${player.seat}`}
                    onContextMenu={(e) => {
                      e.preventDefault();
                      if (!isRulesActive) {
                        onOpenContextMenu(e, { kind: 'library', seat: player.seat, isSelf: false });
                      }
                    }}
                    title={
                      isRulesActive
                        ? `Library (${player.library_count} cards)`
                        : `Library (${player.library_count} cards) · Right-click to shuffle or mill`
                    }
                  >
                    Lib {player.library_count}
                  </button>
                  <button
                    type="button"
                    className={`zone-chip-btn ${player.graveyard.length > 0 ? 'has-cards' : ''} ${
                      !isRulesActive && drag?.activeDropZone === `graveyard:${player.seat}` ? 'drop-hover' : ''
                    }`}
                    data-drop-zone={isRulesActive ? undefined : `graveyard:${player.seat}`}
                    onClick={() => onOpenPile(player.seat, 'graveyard')}
                    title={
                      topGy
                        ? `Graveyard (${player.graveyard.length}) · Top: ${topGyCard?.name ?? 'Face-down'}`
                        : 'Graveyard (0)'
                    }
                  >
                    GY {player.graveyard.length}
                  </button>
                  <button
                    type="button"
                    className={`zone-chip-btn ${player.exile.length > 0 ? 'has-cards' : ''} ${
                      !isRulesActive && drag?.activeDropZone === `exile:${player.seat}` ? 'drop-hover' : ''
                    }`}
                    data-drop-zone={isRulesActive ? undefined : `exile:${player.seat}`}
                    onClick={() => onOpenPile(player.seat, 'exile')}
                    title={
                      topExile
                        ? `Exile (${player.exile.length}) · Top: ${topExileCard?.name ?? 'Face-down'}`
                        : 'Exile (0)'
                    }
                  >
                    Ex {player.exile.length}
                  </button>
                  <button
                    type="button"
                    className={`zone-chip-btn cmd-chip ${player.command.length > 0 ? 'has-cards' : ''} ${
                      !isRulesActive && drag?.activeDropZone === `command:${player.seat}` ? 'drop-hover' : ''
                    }`}
                    data-drop-zone={isRulesActive ? undefined : `command:${player.seat}`}
                    onClick={() => onOpenPile(player.seat, 'command')}
                    onPointerEnter={(e) => {
                      if (e.pointerType === 'touch' || tableStore.getDrag()) return;
                      if (firstCmdr && firstCmdrCard) {
                        tableStore.setHovered({
                          card: firstCmdrCard,
                          activeFace: firstCmdr.active_face,
                          obj: firstCmdr,
                          anchorX: e.clientX,
                        });
                      }
                    }}
                    onPointerLeave={() => {
                      const cur = tableStore.getHovered();
                      if (cur && firstCmdr && cur.obj?.id === firstCmdr.id) {
                        tableStore.setHovered(null);
                      }
                    }}
                    title={commandTitle}
                  >
                    Cmd {player.command.length}
                  </button>
                  {!hideFocusButton && (
                    <button
                      className="mini-hud-btn focus-btn"
                      onClick={() => tableStore.setFocusedOpponent(player.seat)}
                      title={`Expand ${player.name}'s battlefield for close inspection`}
                    >
                      ⤢
                    </button>
                  )}
                </div>
              </div>
            </>
          )}
        </div>

        <div className="player-body">
          <BoardSurface
            seat={player.seat}
            objects={player.battlefield}
            allPlayers={allPlayers}
            catalog={catalog}
            isSelf={isSelf}
            canAct={canAct}
            mySeat={mySeat}
            imageTier={isSelf ? 'normal' : 'small'}
            hiddenBasicLandIds={hiddenBasicLandIds}
            compact={Boolean(compactMode)}
            isRulesActive={isRulesActive}
            playableCardIds={isSelf ? playableCardIds : undefined}
            playableCardLabels={isSelf ? playableCardLabels : undefined}
            onRulesCardClick={isSelf ? onRulesCardClick : undefined}
            attackingIds={attackingIds}
            blockingIds={blockingIds}
            legalTargetObjectIds={legalTargetObjectIds}
            selectedTargetObjectId={selectedTargetObjectId}
            pendingPickMode={pendingPickMode}
            turnEpoch={turnEpoch}
            onCommand={onCommand}
            onOpenContextMenu={onOpenContextMenu}
            onPickTargetObject={onPickTargetObject}
          />

          {isSelf && !compactPiles && (
            <div className="zone-piles">
            <div
              className={`zone-pile ${!isRulesActive && drag?.activeDropZone === `library:${player.seat}` ? 'drop-hover' : ''}`}
              data-drop-zone={isRulesActive ? undefined : `library:${player.seat}`}
              onClick={() => {
                if (isSelf && canAct && !isRulesActive) {
                  sfx.draw();
                  onCommand(cmd.draw(player.seat, 1));
                }
              }}
              onContextMenu={(e) => {
                e.preventDefault();
                if (!isRulesActive) {
                  onOpenContextMenu(e, { kind: 'library', seat: player.seat, isSelf });
                }
              }}
              onPointerEnter={(e) => {
                if (libraryTop && !tableStore.getDrag()) {
                  tableStore.setHovered({ card: libraryTop, activeFace: 0, anchorX: e.clientX });
                }
              }}
              onPointerLeave={() => {
                if (libraryTop) tableStore.setHovered(null);
              }}
              title={
                isRulesActive
                  ? libraryTop?.name ?? `Library (${player.library_count} cards)`
                  : isSelf
                    ? 'Click to draw 1 • Right-click for shuffle/mill/look/search/mulligan'
                    : 'Right-click to shuffle or mill'
              }
            >
              <div className="zone-pile-title">
                <span>Lib</span>
                <span className="zone-pile-count">{player.library_count}</span>
              </div>
              <div className="zone-pile-sub">
                {isRulesActive ? (libraryTop?.name ?? 'Deck') : isSelf ? 'Draw' : 'Menu'}
              </div>
            </div>

            <div
              className={`zone-pile ${
                isRulesActive && isSelf && player.graveyard.some((o) => playableCardIds?.has(o.id))
                  ? 'is-rules-playable'
                  : ''
              } ${!isRulesActive && drag?.activeDropZone === `graveyard:${player.seat}` ? 'drop-hover' : ''}`}
              data-drop-zone={isRulesActive ? undefined : `graveyard:${player.seat}`}
              onClick={() => onOpenPile(player.seat, 'graveyard')}
            >
              <div className="zone-pile-title">
                <span>GY</span>
                {isRulesActive && isSelf && player.graveyard.some((o) => playableCardIds?.has(o.id)) ? (
                  <span className="cmd-cast-pill">PLAY</span>
                ) : (
                  <span className="zone-pile-count">{player.graveyard.length}</span>
                )}
              </div>
              {topGy && <div className="zone-pile-sub">{topGyCard?.name ?? 'Face-down'}</div>}
            </div>

            <div
              className={`zone-pile ${
                isRulesActive && isSelf && player.exile.some((o) => playableCardIds?.has(o.id))
                  ? 'is-rules-playable'
                  : ''
              } ${!isRulesActive && drag?.activeDropZone === `exile:${player.seat}` ? 'drop-hover' : ''}`}
              data-drop-zone={isRulesActive ? undefined : `exile:${player.seat}`}
              onClick={() => onOpenPile(player.seat, 'exile')}
            >
              <div className="zone-pile-title">
                <span>Exile</span>
                {isRulesActive && isSelf && player.exile.some((o) => playableCardIds?.has(o.id)) ? (
                  <span className="cmd-cast-pill">PLAY</span>
                ) : (
                  <span className="zone-pile-count">{player.exile.length}</span>
                )}
              </div>
              {topExile && <div className="zone-pile-sub">{topExileCard?.name ?? 'Face-down'}</div>}
            </div>

            <div
              className={`zone-pile cmd-pile ${player.command.length > 0 ? 'has-cmd' : ''} ${
                playableCmdr ? 'is-rules-playable' : ''
              } ${!isRulesActive && drag?.activeDropZone === `command:${player.seat}` ? 'drop-hover' : ''}`}
              data-drop-zone={isRulesActive ? undefined : `command:${player.seat}`}
              onClick={() => {
                if (isRulesActive && isSelf && playableCmdr && player.command.length === 1) {
                  onRulesCardClick?.(playableCmdr, playableCmdrCard, true);
                  return;
                }
                onOpenPile(player.seat, 'command');
              }}
            >
              <div className="zone-pile-title">
                <span>Cmd</span>
                {playableCmdr ? (
                  <span className="cmd-cast-pill">CAST</span>
                ) : (
                  <span className="zone-pile-count">{player.command.length}</span>
                )}
              </div>
              {player.command.map((commander) => {
                const card = resolveCard(commander, catalog);
                const playable = Boolean(isRulesActive && isSelf && playableCardIds?.has(commander.id));
                return (
                  <div
                    key={commander.id}
                    className={`zone-pile-sub cmd-drag-handle ${playable ? 'is-castable' : ''}`}
                    title={
                      isRulesActive
                        ? playable
                          ? `Click to cast ${card?.name ?? 'Commander'} from Command Zone`
                          : 'Click to inspect Command Zone'
                        : 'Drag to stack/battlefield • Double-click to cast • Click to open pile • Right-click for actions'
                    }
                    onClick={(e) => {
                      e.stopPropagation();
                      if (isRulesActive) {
                        if (isSelf) {
                          onRulesCardClick?.(commander, card, playable);
                        } else {
                          onOpenPile(player.seat, 'command');
                        }
                        return;
                      }
                      if (!canAct) {
                        onOpenPile(player.seat, 'command');
                      }
                    }}
                    onPointerEnter={(e) => {
                      if (tableStore.getDrag()) return;
                      if (card) {
                        tableStore.setHovered({
                          card,
                          activeFace: commander.active_face,
                          obj: commander,
                          anchorX: e.clientX,
                        });
                      }
                    }}
                    onPointerLeave={() => tableStore.setHovered(null)}
                    onPointerDown={(e) => {
                      if (!canAct || isRulesActive) return;
                      e.stopPropagation();
                      startCardPointerGesture({
                        e,
                        sourceKind: 'command',
                        sourceSeat: player.seat,
                        obj: commander,
                        card,
                        mySeat,
                        sendCommand: onCommand,
                        onQuickClick: () => {
                          if (cmdClickTimerRef.current !== null) {
                            clearTimeout(cmdClickTimerRef.current);
                          }
                          cmdClickTimerRef.current = window.setTimeout(() => {
                            cmdClickTimerRef.current = null;
                            onOpenPile(player.seat, 'command');
                          }, 320);
                        },
                        onDoubleClick: () => {
                          if (cmdClickTimerRef.current !== null) {
                            clearTimeout(cmdClickTimerRef.current);
                            cmdClickTimerRef.current = null;
                          }
                          sfx.cast();
                          onCommand(cmd.cast(commander.id));
                        },
                      });
                    }}
                    onContextMenu={(e) => {
                      e.preventDefault();
                      e.stopPropagation();
                      onOpenContextMenu(e, { kind: 'object', obj: commander });
                    }}
                  >
                    {card?.name ?? 'Commander'}
                  </div>
                );
              })}
            </div>
          </div>
          )}
          {Boolean(compactMode) && renderLandStrip(true)}
          {Boolean(compactMode) && renderRevealedStrip(true)}
        </div>

        {!compactMode && renderLandStrip(false)}
        {!compactMode && renderRevealedStrip(false)}

        {overflowPos && !isSelf && (
          <div
            className="compact-opp-overflow-popover"
            style={{ top: overflowPos.top, right: overflowPos.right }}
            onClick={(e) => e.stopPropagation()}
          >
            <div className="compact-overflow-title">
              <span>{player.name}</span>
              {botInfo && (
                <span className="compact-overflow-sub">
                  {botInfo.engine[0] === 'Sparky_llm' ? 'Sparky' : 'Bot'} · {botInfo.status}
                </span>
              )}
            </div>

            <div className="compact-overflow-zones">
              <button
                type="button"
                className="zone-chip-btn"
                data-drop-zone={isRulesActive ? undefined : `library:${player.seat}`}
                onClick={() => setOverflowPos(null)}
              >
                Lib {player.library_count}
              </button>
              <button
                type="button"
                className={`zone-chip-btn ${player.graveyard.length > 0 ? 'has-cards' : ''}`}
                data-drop-zone={isRulesActive ? undefined : `graveyard:${player.seat}`}
                onClick={() => {
                  setOverflowPos(null);
                  onOpenPile(player.seat, 'graveyard');
                }}
              >
                GY {player.graveyard.length}
              </button>
              <button
                type="button"
                className={`zone-chip-btn ${player.exile.length > 0 ? 'has-cards' : ''}`}
                data-drop-zone={isRulesActive ? undefined : `exile:${player.seat}`}
                onClick={() => {
                  setOverflowPos(null);
                  onOpenPile(player.seat, 'exile');
                }}
              >
                Ex {player.exile.length}
              </button>
              <button
                type="button"
                className={`zone-chip-btn cmd-chip ${player.command.length > 0 ? 'has-cards' : ''}`}
                data-drop-zone={isRulesActive ? undefined : `command:${player.seat}`}
                onClick={() => {
                  setOverflowPos(null);
                  onOpenPile(player.seat, 'command');
                }}
              >
                Cmd {player.command.length}
              </button>
            </div>

            {canAct && !isRulesActive && (
              <div className="compact-overflow-life-row">
                <button type="button" onClick={() => onCommand(cmd.adjustLife(player.seat, -5))}>
                  -5
                </button>
                <button type="button" onClick={() => onCommand(cmd.adjustLife(player.seat, -1))}>
                  -1
                </button>
                <span className="compact-overflow-life-val">{player.life}</span>
                <button type="button" onClick={() => onCommand(cmd.adjustLife(player.seat, 1))}>
                  +1
                </button>
                <button type="button" onClick={() => onCommand(cmd.adjustLife(player.seat, 5))}>
                  +5
                </button>
              </div>
            )}

            <div className="compact-overflow-actions">
              {onTogglePin && (
                <button
                  type="button"
                  aria-pressed={switcherPinned}
                  title={switcherPinned ? 'Follow the active opponent' : 'Return to this board each turn'}
                  onClick={() => {
                    setOverflowPos(null);
                    onTogglePin();
                  }}
                >
                  {switcherPinned ? 'Unpin and follow turns' : 'Pin this opponent'}
                </button>
              )}
              <button
                type="button"
                onClick={() => {
                  setOverflowPos(null);
                  tableStore.setFocusedOpponent(player.seat);
                }}
              >
                ⤢ Inspect Board
              </button>
              <button
                type="button"
                onClick={() => {
                  setOverflowPos(null);
                  onOpenPlayerDetails(player.seat);
                }}
              >
                CD &amp; Counters ({maxCmdrDmg}/21)
              </button>
              {botInfo && canControlBot && onControlBot && (
                <button
                  type="button"
                  onClick={() => {
                    onControlBot(player.seat, botInfo.paused ? ['Resume'] : ['Pause']);
                    setOverflowPos(null);
                  }}
                >
                  {botInfo.paused ? '▶ Resume Bot' : '⏸ Pause Bot'}
                </button>
              )}
              {botInfo && canControlBot && onControlBot && !isRulesActive && (
                <button
                  type="button"
                  className="danger"
                  onClick={() => {
                    onControlBot(player.seat, ['Remove']);
                    setOverflowPos(null);
                  }}
                >
                  ✕ Remove Bot
                </button>
              )}
            </div>
          </div>
        )}
      </div>
    );
  },
);

PlayerArea.displayName = 'PlayerArea';
