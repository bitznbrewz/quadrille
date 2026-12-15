import React, { useEffect, useMemo, useRef } from 'react';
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

    useEffect(() => {
      return () => {
        if (cmdClickTimerRef.current !== null) {
          clearTimeout(cmdClickTimerRef.current);
          cmdClickTimerRef.current = null;
        }
      };
    }, []);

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

    const topGy = player.graveyard[0];
    const topGyCard = resolveCard(topGy, catalog);
    const topExile = player.exile[player.exile.length - 1];
    const topExileCard = resolveCard(topExile, catalog);
    const firstCmdr = player.command[0];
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

    return (
      <div className={areaClasses.join(' ')}>
        <div
          className={`player-header ${!isSelf ? 'is-opp-header' : ''} ${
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
          {isSelf ? (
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
                <CmdrDamageTrack
                  maxDamage={maxCmdrDmg}
                  onClick={() => onOpenPlayerDetails(player.seat)}
                />
                {counterEntries.map(([k, v]) => (
                  <button
                    key={k}
                    className="counter-chip"
                    onClick={() => onOpenPlayerDetails(player.seat)}
                  >
                    {k}: {v}
                  </button>
                ))}
                {player.commander_casts.map((c) => (
                  <span
                    key={c.commander_name}
                    className="counter-chip static-chip"
                    title="Commander cast tax (+2 per cast)"
                  >
                    Tax +{c.count * 2}
                  </span>
                ))}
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
                  {player.commander_casts.map((c) => (
                    <span
                      key={c.commander_name}
                      className="counter-chip static-chip"
                      title="Commander cast tax (+2 per cast)"
                    >
                      Tax +{c.count * 2}
                    </span>
                  ))}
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

                <div className="player-header-actions" onClick={(e) => e.stopPropagation()}>
                  <button
                    className="mini-hud-btn focus-btn"
                    onClick={() => tableStore.setFocusedOpponent(player.seat)}
                    title={`Expand ${player.name}'s battlefield for close inspection`}
                  >
                    ⤢ Focus
                  </button>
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
            isRulesActive={isRulesActive}
            playableCardIds={isSelf ? playableCardIds : undefined}
            playableCardLabels={isSelf ? playableCardLabels : undefined}
            onRulesCardClick={isSelf ? onRulesCardClick : undefined}
            attackingIds={attackingIds}
            blockingIds={blockingIds}
            legalTargetObjectIds={legalTargetObjectIds}
            selectedTargetObjectId={selectedTargetObjectId}
            pendingPickMode={pendingPickMode}
            onCommand={onCommand}
            onOpenContextMenu={onOpenContextMenu}
            onPickTargetObject={onPickTargetObject}
          />

          <div className={`zone-piles ${isSelf ? '' : 'is-opp-rail'}`}>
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
              title={
                isRulesActive
                  ? `Library (${player.library_count} cards)`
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
                {isRulesActive ? 'Deck' : isSelf ? 'Draw' : 'Menu'}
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
                if (isRulesActive && isSelf && playableCmdr) {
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
              {firstCmdr && (
                <div
                  className={`zone-pile-sub cmd-drag-handle ${playableCmdr ? 'is-castable' : ''}`}
                  title={
                    isRulesActive
                      ? playableCmdr
                        ? `Click to cast ${playableCmdrCard?.name ?? 'Commander'} from Command Zone`
                        : 'Click to inspect Command Zone'
                      : 'Drag to stack/battlefield • Double-click to cast • Click to open pile • Right-click for actions'
                  }
                  onClick={(e) => {
                    e.stopPropagation();
                    if (isRulesActive) {
                      if (isSelf && playableCmdr) {
                        onRulesCardClick?.(playableCmdr, playableCmdrCard, true);
                      } else if (isSelf && firstCmdr) {
                        onRulesCardClick?.(firstCmdr, firstCmdrCard, false);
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
                    const hoverTarget = playableCmdr ?? firstCmdr;
                    const hoverCard = playableCmdr ? playableCmdrCard : firstCmdrCard;
                    if (hoverCard) {
                      tableStore.setHovered({
                        card: hoverCard,
                        activeFace: hoverTarget.active_face,
                        obj: hoverTarget,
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
                      obj: firstCmdr,
                      card: firstCmdrCard,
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
                        onCommand(cmd.cast(firstCmdr.id));
                      },
                    });
                  }}
                  onContextMenu={(e) => {
                    e.preventDefault();
                    e.stopPropagation();
                    onOpenContextMenu(e, { kind: 'object', obj: firstCmdr });
                  }}
                >
                  {(playableCmdr ? playableCmdrCard : firstCmdrCard)?.name ?? 'Commander'}
                </div>
              )}
            </div>
          </div>
        </div>

        {!isSelf && collapsedLandGroups.length > 0 && (
          <div className="opp-land-strip">
            {collapsedLandGroups.map((g) => (
              <span
                key={g.key}
                className={`opp-land-chip ${g.tapped ? 'is-tapped' : ''}`}
                data-arrow-anchor={g.memberIds.map((id) => `obj:${id}`).join(' ')}
                title={`${g.name} ×${g.count}${g.tapped ? ' (tapped)' : ''} — click to Focus, right-click for actions`}
                onPointerEnter={(e) => {
                  if (tableStore.getDrag()) return;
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
        )}

        {!isSelf && player.revealed_hand_cards.length > 0 && (
          <div className="revealed-strip">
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
        )}
      </div>
    );
  },
);

PlayerArea.displayName = 'PlayerArea';
