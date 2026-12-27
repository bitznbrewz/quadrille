import React, { useEffect, useMemo, useRef, useState } from 'react';
import { createPortal } from 'react-dom';
import {
  BotEngine,
  BotEngineName,
  BotPresetDeck,
  CardRef,
  MulliganSeatStatus,
  OpeningHandStage,
  PlayerView,
  RulesAction,
  RulesAttackAssignment,
  RulesBlockAssignment,
  RulesLegalChoice,
  RulesPrompt,
  RulesSeatReadiness,
  RulesStateView,
  RulesTarget,
  Seat,
  TableView,
  VisibleObject,
  activeFace,
  faceImageUrl,
  resolveCard,
} from '../protocol';
import { tableStore } from '../store/tableStore';
import { sfx } from '../engine/sfx';
import { CardPress, classifyCardClick } from '../engine/touchGestures';
import { CardCoverageWidget, CompileJobState } from './CardCoverageWidget';
import { CardTile, canHoverCard } from './CardTile';
import { LibraryTop } from './LibraryTop';

/* ==================== SHARED RESOLUTION HELPERS ==================== */

interface ResolvedBoardObj {
  obj: VisibleObject;
  player: PlayerView;
  card: CardRef | null;
}

function findObjectInView(
  oid: number,
  view: TableView,
  catalog: ReadonlyMap<number, CardRef>,
): ResolvedBoardObj | null {
  for (const player of view.players) {
    const found =
      player.battlefield.find((o) => o.id === oid) ??
      player.hand.find((o) => o.id === oid) ??
      player.command.find((o) => o.id === oid) ??
      player.graveyard.find((o) => o.id === oid) ??
      player.exile.find((o) => o.id === oid);
    if (found) {
      return { obj: found, player, card: resolveCard(found, catalog) };
    }
  }
  return null;
}

function formatObjectTraits(obj: VisibleObject, card: CardRef | null): string | null {
  if (!card) return null;
  const face = activeFace(card, obj.active_face);
  if (face.power === null || face.toughness === null) return null;
  const pt = `${face.power}/${face.toughness}`;
  if (obj.face_down || !card.is_token || card.layout !== 'token') return pt;
  const trait = face.oracle_text.split('\n', 1)[0].trim();
  return trait && trait !== card.name ? `${pt} · ${trait}` : pt;
}

// The engine supplies stable "Name (#id)" option labels. Only augment
// exact matches to public tokens, preserving order and submitted indices.
function visibleTokenOptions(
  options: string[], view: TableView, catalog: ReadonlyMap<number, CardRef>,
): string[] {
  const labels = new Map<string, string>();
  for (const player of view.players) {
    for (const obj of player.battlefield) {
      if (obj.face_down) continue;
      const card = resolveCard(obj, catalog);
      if (!card?.is_token) continue;
      const traits = formatObjectTraits(obj, card);
      if (traits) labels.set(`${card.name} (#${obj.id})`, traits);
    }
  }
  return options.map((opt) => {
    const traits = labels.get(opt);
    return traits ? `${opt} — ${traits}` : opt;
  });
}

export interface ResolvedTargetDisplay {
  badge: string;
  label: string;
  sub: string;
  tone: 'player' | 'permanent' | 'stack' | 'neutral';
  hoverCard?: CardRef | null;
  hoverObj?: VisibleObject;
}

export function resolveRulesTargetDisplay(
  target: RulesTarget | null,
  fallbackDescription: string,
  view: TableView,
  catalog: ReadonlyMap<number, CardRef>,
  mySeat: Seat | null,
): ResolvedTargetDisplay {
  if (!target) {
    return {
      badge: 'SPELL',
      label: fallbackDescription,
      sub: 'No target',
      tone: 'neutral',
    };
  }
  if (target[0] === 'Player') {
    const seat = target[1];
    const p = view.players.find((pl) => pl.seat === seat);
    const isMe = mySeat !== null && seat === mySeat;
    return {
      badge: 'PLAYER',
      label: p ? `${p.name}${isMe ? ' (You)' : ''}` : `Seat ${seat + 1}`,
      sub: p ? `${p.life} life` : `Seat ${seat + 1}`,
      tone: 'player',
    };
  }
  if (target[0] === 'Permanent') {
    const oid = target[1];
    const resolved = findObjectInView(oid, view, catalog);
    if (resolved) {
      const pt = formatObjectTraits(resolved.obj, resolved.card);
      const parts: string[] = [resolved.player.name];
      if (pt) parts.push(pt);
      if (resolved.obj.tapped) parts.push('Tapped');
      return {
        badge: 'PERM',
        label: resolved.card?.name ?? `Permanent #${oid}`,
        sub: parts.join(' · '),
        tone: 'permanent',
        hoverCard: resolved.card,
        hoverObj: resolved.obj,
      };
    }
    return {
      badge: 'PERM',
      label: fallbackDescription || `Permanent #${oid}`,
      sub: `#${oid}`,
      tone: 'permanent',
    };
  }
  // Stack_item
  const sid = target[1];
  const st = view.stack.find((s) => s.id === sid);
  if (st) {
    const ctrl = view.players.find((p) => p.seat === st.controller);
    const card = resolveCard(st, catalog);
    return {
      badge: 'STACK',
      label: st.label,
      sub: `${ctrl?.name ?? `Seat ${st.controller + 1}`}'s spell on stack`,
      tone: 'stack',
      hoverCard: card,
    };
  }
  return {
    badge: 'STACK',
    label: fallbackDescription || `Stack #${sid}`,
    sub: `Stack item #${sid}`,
    tone: 'stack',
  };
}

/* ==================== 1. RULES-ENFORCED LOBBY PANEL ==================== */

export interface RulesLobbyPanelProps {
  rulesState: RulesStateView;
  maxSeats: number;
  mySeat: Seat | null;
  presets: BotPresetDeck[];
  canManageBots: boolean;
  addingBot: boolean;
  starting: boolean;
  deckImporting?: boolean;
  onLoadPresetDeck: (presetId: string) => void;
  onOpenDeckImport: () => void;
  onAddBotSeat: (seatNumber: number) => void;
  onRemoveBot?: (seat: Seat) => void;
  onFillBotsAndStart: (engine: BotEngine) => void;
  onStartRulesGame: () => void;
  onSwitchToManual: () => void;
  onSetMaxSeats?: (maxSeats: number) => void;
  compileState: CompileJobState;
  onCompileMissing: (opts: {
    compileCatalog: boolean;
    compileRules: boolean;
    targetSeat?: Seat | null;
  }) => void;
  onRequestEngineUpgrade?: (opts: { targetSeat?: Seat | null }) => void;
  upgradeRequestingTarget?: Seat | 'self' | null;
}

export const RulesLobbyPanel: React.FC<RulesLobbyPanelProps> = ({
  rulesState,
  maxSeats,
  mySeat,
  presets,
  canManageBots,
  addingBot,
  starting,
  deckImporting = false,
  onLoadPresetDeck,
  onOpenDeckImport,
  onAddBotSeat,
  onRemoveBot,
  onFillBotsAndStart,
  onStartRulesGame,
  onSwitchToManual,
  onSetMaxSeats,
  compileState,
  onCompileMissing,
  onRequestEngineUpgrade,
  upgradeRequestingTarget = null,
}) => {
  const [fillEngine, setFillEngine] = useState<BotEngineName>('Heuristic');
  const [selectedPresetId, setSelectedPresetId] = useState<string>(presets[0]?.id ?? '');
  const [selectedForgeSeat, setSelectedForgeSeat] = useState<Seat | null>(null);

  useEffect(() => {
    if (!selectedPresetId && presets.length > 0) {
      setSelectedPresetId(presets[0].id);
    }
  }, [presets, selectedPresetId]);

  const seatCount = Math.max(2, Math.min(4, maxSeats));
  const readinessBySeat = useMemo(() => {
    const map = new Map<Seat, RulesSeatReadiness>();
    for (const s of rulesState.seats_readiness) {
      map.set(s.seat, s);
    }
    return map;
  }, [rulesState.seats_readiness]);

  const minAllowedSeats = useMemo(() => {
    let minSeats = 2;
    for (const s of rulesState.seats_readiness) {
      if (s.seat + 1 > minSeats) minSeats = s.seat + 1;
    }
    return Math.min(4, minSeats);
  }, [rulesState.seats_readiness]);

  const myReadiness = mySeat !== null ? readinessBySeat.get(mySeat) ?? null : null;
  const seatedCount = rulesState.seats_readiness.length;
  const openSeatsCount = Math.max(0, seatCount - seatedCount);
  const hasOpenSeats = openSeatsCount > 0;
  const getLaunchBlocker = () => {
    if (starting) return 'Starting the game…';
    if (!canManageBots) return 'Waiting for a seated player to start the game.';
    if (compileState.active) return 'Card compilation in progress…';
    if (addingBot) return 'Seating bot…';
    const blocked = rulesState.seats_readiness.find((seat) => !seat.deck_valid && seat.coverage?.rules_fallback);
    if (blocked?.coverage && blocked.deck_name) {
      const count = blocked.coverage.rules_fallback;
      return `${blocked.name} has ${count} unsupported ${count === 1 ? 'card' : 'cards'}. Compile missing cards or choose another deck.`;
    }
    if (mySeat !== null && !myReadiness?.deck_valid) return 'Choose or import your deck to start.';
    const missingDeck = rulesState.seats_readiness.find((seat) => !seat.deck_valid);
    if (missingDeck) return `Waiting for ${missingDeck.name} to load a valid deck.`;
    // Filling can satisfy the two-player minimum without inviting another player.
    return seatedCount >= 2 && !rulesState.can_start ? rulesState.start_blocker : null;
  };
  const launchBlocker = getLaunchBlocker();
  const quickPresets = presets.slice(0, 6);

  const countMissing = (cov: NonNullable<RulesSeatReadiness['coverage']>): number => {
    const partialNames = cov.upgrade_webhook_configured
      ? cov.partial_rules_cards.map(([name]) => name)
      : [];
    return new Set([
      ...cov.missing_catalog_cards,
      ...cov.missing_rules_cards,
      ...partialNames,
    ]).size;
  };

  const forgeCandidateSeats = useMemo(() => {
    const hasRecentJobFor = (seat: Seat): boolean => {
      const normalized = mySeat !== null && seat === mySeat ? null : seat;
      const matchesJob = (compileState.targetSeat ?? null) === normalized;
      return matchesJob && (compileState.active || compileState.result !== null || compileState.error !== null);
    };

    const candidates = rulesState.seats_readiness.filter((s) => {
      if (!s.coverage) return false;
      const canEditSeat = (mySeat !== null && s.seat === mySeat) || (canManageBots && s.is_bot);
      if (!canEditSeat) return false;
      const missing =
        s.coverage.missing_catalog_cards.length > 0 ||
        s.coverage.missing_rules_cards.length > 0 ||
        (Boolean(s.coverage.upgrade_webhook_configured) &&
          s.coverage.partial_rules_cards.length > 0);
      return missing || hasRecentJobFor(s.seat);
    });

    // Prioritize mySeat first, then seat index ascending
    candidates.sort((a, b) => {
      const aMe = mySeat !== null && a.seat === mySeat ? 0 : 1;
      const bMe = mySeat !== null && b.seat === mySeat ? 0 : 1;
      if (aMe !== bMe) return aMe - bMe;
      return a.seat - b.seat;
    });
    return candidates;
  }, [rulesState.seats_readiness, mySeat, canManageBots, compileState]);

  const activeForgeSeat = useMemo(() => {
    if (forgeCandidateSeats.length === 0) return null;
    if (selectedForgeSeat !== null) {
      const found = forgeCandidateSeats.find((s) => s.seat === selectedForgeSeat);
      if (found) return found;
    }
    return forgeCandidateSeats[0] ?? null;
  }, [forgeCandidateSeats, selectedForgeSeat]);

  return (
    <div className="rules-lobby-stage">
      <div className="rules-lobby-card">
        <div className="rules-lobby-head">
          <div>
            <div className="rules-lobby-eyebrow">CR ENGINE · RULES-ENFORCED MODE</div>
            <h2>Commander Table Lobby</h2>
            <p className="rules-lobby-sub">
              Invite friends with the room link or fill open seats with bots.
            </p>
          </div>
          {canManageBots && (
            <button
              type="button"
              className="rules-mode-back-btn"
              disabled={starting}
              onClick={onSwitchToManual}
              title="Switch room back to freeform Manual Sandbox mode"
            >
              Switch to Manual Sandbox
            </button>
          )}
        </div>

        {/* 2-4 Player Table Size Selector */}
        {canManageBots && onSetMaxSeats && (
          <div className="rules-lobby-size-row">
            <span className="rules-fill-label">Table size</span>
            <div className="rules-segmented-pill" role="group" aria-label="Commander player count">
              {[2, 3, 4].map((n) => {
                const blocked = n < minAllowedSeats;
                return (
                  <button
                    key={n}
                    type="button"
                    disabled={blocked || starting}
                    className={seatCount === n ? 'is-active' : ''}
                    onClick={() => {
                      if (seatCount !== n) onSetMaxSeats(n);
                    }}
                    title={
                      blocked
                        ? `Remove seated players or bots above seat ${n} first`
                        : `Configure table for ${n} players`
                    }
                  >
                    {n} Players
                  </button>
                );
              })}
            </div>
          </div>
        )}

        {/* Local Human Seat Deck Picker */}
        {mySeat !== null && (
          <div className="rules-deck-picker-box">
            <div className="rules-deck-picker-head">
              <div>
                <strong>Your Deck</strong>{' '}
                {myReadiness?.deck_name ? (
                  <span className="rules-deck-ready-note">
                    Loaded: {myReadiness.commander_name ?? myReadiness.deck_name}
                  </span>
                ) : (
                  <span className="rules-deck-needed-note">
                    Choose a preset or import a decklist
                  </span>
                )}
              </div>
              <button type="button" disabled={starting} onClick={onOpenDeckImport}>
                Import Custom Deck…
              </button>
            </div>

            {presets.length > 0 && (
              <>
                <div className="rules-preset-chips">
                  {quickPresets.map((p) => {
                    const isLoaded =
                      myReadiness?.deck_name === p.name ||
                      myReadiness?.commander_name === p.commander;
                    return (
                      <button
                        key={p.id}
                        type="button"
                        className={`rules-preset-chip ${isLoaded ? 'is-loaded' : ''}`}
                        disabled={starting}
                        onClick={() => {
                          setSelectedPresetId(p.id);
                          onLoadPresetDeck(p.id);
                        }}
                        title={`${p.name} — Commander: ${p.commander} (${p.source_label})`}
                      >
                        <span className="rules-preset-name">{p.name}</span>
                        <span className="rules-preset-cmdr">{p.commander}</span>
                      </button>
                    );
                  })}
                </div>

                {presets.length > quickPresets.length && (
                  <div className="rules-preset-select-row">
                    <select
                      aria-label="More preset decks"
                      disabled={starting}
                      value={
                        presets.slice(quickPresets.length).some((p) => p.id === selectedPresetId)
                          ? selectedPresetId
                          : ''
                      }
                      onChange={(e) => {
                        const id = e.target.value;
                        setSelectedPresetId(id);
                        if (id) onLoadPresetDeck(id);
                      }}
                    >
                      <option value="">More preset decks ({presets.length - quickPresets.length})…</option>
                      {presets.slice(quickPresets.length).map((p) => (
                        <option key={p.id} value={p.id}>
                          {p.name} — {p.commander}
                        </option>
                      ))}
                    </select>
                  </div>
                )}
              </>
            )}
          </div>
        )}

        {/* Seat Readiness Grid (2-4 Seats) */}
        <div className={`rules-seat-grid seats-${seatCount}`}>
          {Array.from({ length: seatCount }, (_, idx) => {
            const seatInfo = readinessBySeat.get(idx);
            const isMe = mySeat !== null && idx === mySeat;
            if (!seatInfo) {
              return (
                <div key={idx} className="rules-seat-tile is-open">
                  <div className="rules-seat-top">
                    <span className="seat-index">{String(idx + 1).padStart(2, '0')}</span>
                    <span className="rules-seat-name muted">Open Seat</span>
                    {canManageBots && (
                      <button
                        type="button"
                        className="rules-seat-open-act"
                        aria-label={`Customize bot for seat ${idx + 1}`}
                        disabled={addingBot || starting}
                        onClick={() => onAddBotSeat(idx + 1)}
                      >
                        Customize bot…
                      </button>
                    )}
                  </div>
                  <div className="rules-seat-deck-line muted">
                    Invite a friend or let a random bot join.
                  </div>
                </div>
              );
            }

            const statusKind = seatInfo.deck_valid
              ? 'ready'
              : seatInfo.deck_error
                ? 'error'
                : 'waiting';

            return (
              <div
                key={idx}
                className={`rules-seat-tile status-${statusKind} ${isMe ? 'is-me' : ''}`}
              >
                <div className="rules-seat-top">
                  <span className="seat-index">{String(seatInfo.seat + 1).padStart(2, '0')}</span>
                  <span className="rules-seat-name">{seatInfo.name}</span>
                  {isMe && <span className="tag self">You</span>}
                  {seatInfo.is_bot && <span className="tag bot">Bot</span>}
                  {seatInfo.is_bot && canManageBots && onRemoveBot && (
                    <button
                      type="button"
                      className="bot-ctrl-btn danger"
                      disabled={starting}
                      title={`Remove ${seatInfo.name} from Seat ${seatInfo.seat + 1}`}
                      onClick={() => onRemoveBot(seatInfo.seat)}
                    >
                      ✕
                    </button>
                  )}
                  <span className={`rules-status-pill ${statusKind}`}>
                    {statusKind === 'ready'
                      ? '✓ Ready'
                      : statusKind === 'error'
                        ? '✕ Invalid'
                        : 'Needs Deck'}
                  </span>
                </div>
                <div className="rules-seat-footer-row">
                  <div className="rules-seat-deck-line">
                    {seatInfo.commander_name ? (
                      <>
                        <strong>{seatInfo.commander_name}</strong>
                        {seatInfo.deck_name && seatInfo.deck_name !== seatInfo.commander_name && (
                          <span className="rules-deck-sub"> · {seatInfo.deck_name}</span>
                        )}
                      </>
                    ) : seatInfo.deck_name ? (
                      <strong>{seatInfo.deck_name}</strong>
                    ) : (
                      <span className="muted">No deck loaded yet</span>
                    )}
                  </div>
                  {seatInfo.coverage && (() => {
                    const cov = seatInfo.coverage;
                    const missingCount = countMissing(cov);
                    const isComplete =
                      cov.missing_rules_cards.length === 0 &&
                      cov.missing_catalog_cards.length === 0;
                    return (
                      <span
                        className={`rules-cov-pill ${isComplete ? 'complete' : 'missing'}`}
                        title={
                          isComplete
                            ? `All cards have rules and catalog entries (${cov.total_unique} unique cards)`
                            : `${missingCount} card(s) missing from Catalog or CR Rules (${cov.rules_full} full, ${cov.rules_partial} partial, ${cov.rules_fallback} fallback)`
                        }
                      >
                        {isComplete ? '✓ Compiled' : `✦ ${missingCount} uncompiled`}
                      </span>
                    );
                  })()}
                </div>
                {!!seatInfo.coverage?.partial_rules_cards.length && (
                  <details>
                    <summary>{seatInfo.coverage.rules_partial} partially supported</summary>
                    {seatInfo.coverage.partial_rules_cards.map(([name, reason]) => (
                      <div key={name}>{name} — {reason}</div>
                    ))}
                  </details>
                )}
                {seatInfo.deck_error && (
                  <div className="rules-seat-error">{seatInfo.deck_error}</div>
                )}
              </div>
            );
          })}
        </div>

        {/* Sparky Card Forge (Lobby Coverage & 1-Click Compilation) */}
        {activeForgeSeat && activeForgeSeat.coverage && (
          <div className="rules-lobby-forge-wrap">
            {forgeCandidateSeats.length > 1 && (
              <div className="rules-lobby-forge-tabs" role="tablist" aria-label="Select seat deck to compile">
                {forgeCandidateSeats.map((seatItem) => {
                  const isSelected = seatItem.seat === activeForgeSeat.seat;
                  const missing = seatItem.coverage ? countMissing(seatItem.coverage) : 0;
                  const label =
                    mySeat !== null && seatItem.seat === mySeat
                      ? `Your Deck (${seatItem.name})`
                      : `Seat ${seatItem.seat + 1} · ${seatItem.name}`;
                  return (
                    <button
                      key={seatItem.seat}
                      type="button"
                      role="tab"
                      aria-selected={isSelected}
                      className={`rules-lobby-forge-tab ${isSelected ? 'is-active' : ''}`}
                      onClick={() => setSelectedForgeSeat(seatItem.seat)}
                    >
                      {label}
                      {missing > 0 ? ` · ${missing}` : ' · ✓'}
                    </button>
                  );
                })}
              </div>
            )}
            <CardCoverageWidget
              compact
              coverage={activeForgeSeat.coverage}
              compileState={compileState}
              disabledReason={
                starting ? 'Game starting…' : deckImporting ? 'Loading deck…' : null
              }
              onCompileMissing={onCompileMissing}
              onRequestEngineUpgrade={onRequestEngineUpgrade}
              upgradeRequesting={upgradeRequestingTarget !== null}
              targetSeat={
                mySeat !== null && activeForgeSeat.seat === mySeat ? null : activeForgeSeat.seat
              }
              seatLabel={
                mySeat !== null && activeForgeSeat.seat === mySeat
                  ? 'Your Seat'
                  : `Seat ${activeForgeSeat.seat + 1} · ${activeForgeSeat.name}`
              }
            />
          </div>
        )}

        <div className="rules-lobby-footer">
          {launchBlocker && <div className="rules-start-blocker" role="status">{launchBlocker}</div>}
          <div className="rules-launch-actions">
            {hasOpenSeats && (
              <div className="rules-fill-bot-group">
                <span className="rules-fill-label">Bot engine</span>
                <div className="rules-segmented-pill" role="group" aria-label="Bot engine for quick start">
                  {(['Heuristic', 'Sparky_llm'] as const).map((engine) => (
                    <button
                      key={engine}
                      type="button"
                      className={fillEngine === engine ? 'is-active' : ''}
                      aria-pressed={fillEngine === engine}
                      disabled={!canManageBots || starting}
                      onClick={() => setFillEngine(engine)}
                    >
                      {engine === 'Heuristic' ? 'Heuristic' : 'Sparky LLM'}
                    </button>
                  ))}
                </div>
              </div>
            )}
            {hasOpenSeats && (
              <button
                type="button"
                className="primary rules-quickstart-btn"
                aria-labelledby="rules-quickstart-title"
                aria-describedby="rules-quickstart-detail"
                disabled={Boolean(launchBlocker) || presets.length === 0}
                onClick={() => onFillBotsAndStart([fillEngine])}
              >
                <span id="rules-quickstart-title">
                  <svg aria-hidden="true" width="19" height="19" viewBox="0 0 24 24" fill="none"
                    stroke="currentColor" strokeWidth="2" strokeLinecap="round" strokeLinejoin="round">
                    <path d="M3 6h2c6 0 8 12 14 12h2m-3-3 3 3-3 3M3 18h2c2 0 3.5-1.5 5-3.5M14 9.5C15.5 7.5 17 6 19 6h2m-3-3 3 3-3 3" />
                  </svg>
                  Fill Bots &amp; Start
                </span>
                <span id="rules-quickstart-detail">
                  Fills {openSeatsCount} open {openSeatsCount === 1 ? 'seat' : 'seats'} with random bot decks and personalities. Play starts immediately.
                </span>
              </button>
            )}
            {(!hasOpenSeats || seatedCount >= 2) && (
              <button
                type="button"
                className={hasOpenSeats ? 'rules-start-btn' : 'primary rules-start-btn'}
                disabled={!rulesState.can_start || Boolean(launchBlocker)}
                onClick={onStartRulesGame}
              >
                Start Rules Game
                {hasOpenSeats && <span>With {seatedCount} seated players only</span>}
              </button>
            )}
          </div>
        </div>
      </div>
    </div>
  );
};

/* ==================== 2. TARGET PICKER OVERLAY ==================== */

// Keep the decision and current assignments mounted while the player checks the board.
const BoardToggle: React.FC = () => {
  const [expanded, setExpanded] = useState(true);
  return (
    <button
      type="button"
      className="compact-board-toggle"
      aria-expanded={expanded}
      aria-label={expanded ? 'Minimize choices to inspect board' : 'Show choices'}
      onClick={() => setExpanded((value) => !value)}
    >
      {expanded ? '⌄' : '⌃'}
    </button>
  );
};

export interface TargetPickerOverlayProps {
  compact: boolean;
  cardName: string;
  choices: RulesLegalChoice[];
  selectedIndex: number | null;
  view: TableView;
  catalog: ReadonlyMap<number, CardRef>;
  mySeat: Seat | null;
  onSelectIndex: (index: number) => void;
  onConfirm: () => void;
  onCancel: () => void;
}

function playDisplay(
  { kind, description }: RulesLegalChoice,
  cardName: string,
  includesSpecial: boolean,
  view: TableView,
  catalog: ReadonlyMap<number, CardRef>,
  mySeat: Seat | null,
): ResolvedTargetDisplay {
  if (kind[0] === 'Special_action') {
    const { action, cost } = kind[1];
    const suspend = action[0] === 'Suspend';
    return {
      badge: 'ACTION',
      tone: 'neutral',
      label: `${suspend ? `Suspend ${action[1]}` : 'Foretell'} · ${cost}`,
      sub: suspend ? `Exile with ${action[1]} time counters` : 'Exile face down. Cast on a later turn.',
    };
  }
  const target = kind[0] === 'Cast_spell' ? kind[1].target : null;
  const display = resolveRulesTargetDisplay(target, description, view, catalog, mySeat);
  if (kind[0] === 'Pass') return display;
  if (kind[0] === 'Play_land') return { ...display, badge: 'LAND', label: `Play ${kind[1].card_name}`, sub: description };

  const spell = kind[1];
  const name = includesSpecial ? `Cast ${spell.card_name}` : spell.card_name;
  if (name.trim().toLowerCase() === cardName.trim().toLowerCase()) return display;
  return {
    ...display,
    label: target ? `${name} → ${display.label}` : name,
    sub: target ? `${display.sub} · MV ${spell.effective_mana_value}` : description,
  };
}

export const TargetPickerOverlay: React.FC<TargetPickerOverlayProps> = ({
  compact,
  cardName,
  choices,
  selectedIndex,
  view,
  catalog,
  mySeat,
  onSelectIndex,
  onConfirm,
  onCancel,
}) => {
  const firstSpell = choices.find((c) => c.kind[0] === 'Cast_spell');
  const manaVal =
    firstSpell && firstSpell.kind[0] === 'Cast_spell'
      ? firstSpell.kind[1].effective_mana_value
      : null;
  const hasAnyTarget = choices.some(
    (c) => c.kind[0] === 'Cast_spell' && c.kind[1].target !== null,
  );
  const selectedChoice =
    selectedIndex !== null ? choices.find((c) => c.index === selectedIndex) ?? null : null;
  const includesSpecial = choices.some((c) => c.kind[0] === 'Special_action');
  const displayFor = (choice: RulesLegalChoice) =>
    playDisplay(choice, cardName, includesSpecial, view, catalog, mySeat);
  const selectedDisplay = selectedChoice && displayFor(selectedChoice);
  const action = selectedChoice?.kind[0] === 'Special_action'
    ? selectedChoice.kind[1].action[0]
    : selectedChoice?.kind[0] === 'Play_land' ? 'Land'
    : selectedChoice?.kind[0] === 'Cast_spell' && selectedChoice.kind[1].card_name.startsWith('Activate: ')
      ? 'Activation' : 'Cast';
  const confirmLabel = includesSpecial && !selectedChoice ? 'Confirm' : `✓ Confirm ${action}`;

  return (
    <div className="rules-dock-bar target-picker-bar" role="dialog" aria-label={`Choose ${hasAnyTarget ? 'target' : 'play'} for ${cardName}`}>
      <div className="rules-dock-head">
        <div className="rules-dock-title">
          <span className="rules-dock-badge cobalt">
            {compact ? (hasAnyTarget ? 'TARGET' : 'PLAY') : (hasAnyTarget ? 'CHOOSE TARGET' : 'CHOOSE PLAY')}
          </span>
          <strong>{compact && selectedDisplay ? selectedDisplay.label : cardName}</strong>
          {manaVal !== null && <span className="rules-dock-meta">MV {manaVal}</span>}
          <span className="rules-dock-sub">
            {compact
              ? selectedDisplay ? 'Selected' : `${choices.length} options`
              : selectedDisplay
              ? `Selected: ${selectedDisplay.label} — click Confirm (Enter)`
              : hasAnyTarget
                ? `Click a highlighted target on the board or select below (${choices.length} legal ${choices.length === 1 ? 'target' : 'targets'})`
                : `Select an option below, then click Confirm (${choices.length} options)`}
          </span>
        </div>
        <div className="rules-dock-actions">
          {compact && <BoardToggle />}
          <button
            type="button"
            className="primary target-confirm-btn"
            disabled={selectedChoice === null}
            onClick={() => {
              tableStore.setHovered(null);
              onConfirm();
            }}
            title={
              selectedChoice
                ? `${action} ${cardName} (Shortcut: Enter)`
                : hasAnyTarget ? 'Select a valid target first' : 'Select a play first'
            }
          >
            {confirmLabel}
          </button>
          <button type="button" data-target-cancel="true" onClick={onCancel}>
            {compact ? 'Cancel' : 'Cancel (Esc)'}
          </button>
        </div>
      </div>
      <div className="target-picker-grid">
        {choices.map((choice) => {
          const display = displayFor(choice);
          const isPicked = selectedIndex === choice.index;
          return (
            <button
              key={choice.index}
              type="button"
              aria-pressed={isPicked}
              className={`target-choice-btn tone-${display.tone} ${isPicked ? 'is-selected' : ''}`}
              onClick={() => {
                onSelectIndex(choice.index);
              }}
              onPointerEnter={(e) => {
                if (canHoverCard(e) && display.hoverCard) {
                  tableStore.setHovered({
                    card: display.hoverCard,
                    activeFace: display.hoverObj?.active_face ?? 0,
                    obj: display.hoverObj,
                    anchorX: e.clientX,
                  });
                }
              }}
              onPointerLeave={() => tableStore.setHovered(null)}
            >
              <span className={`target-kind-tag tone-${display.tone}`}>
                {isPicked ? '✓ ' : ''}
                {display.badge}
              </span>
              <span className="target-choice-text">
                <strong>{display.label}</strong>
                <span>{display.sub}</span>
              </span>
            </button>
          );
        })}
      </div>
    </div>
  );
};

/* ==================== 3. DECLARE ATTACKERS BAR ==================== */

interface DeclareAttackersBarProps {
  compact: boolean;
  eligibleAttackers: number[];
  legalDefenders: Seat[];
  view: TableView;
  catalog: ReadonlyMap<number, CardRef>;
  onSubmit: (assignments: RulesAttackAssignment[]) => void;
}

const DeclareAttackersBar: React.FC<DeclareAttackersBarProps> = ({
  compact,
  eligibleAttackers,
  legalDefenders,
  view,
  catalog,
  onSubmit,
}) => {
  const promptKey = `${eligibleAttackers.join(',')}::${legalDefenders.join(',')}`;
  const [assignments, setAssignments] = useState<Record<number, Seat>>({});

  useEffect(() => {
    setAssignments({});
  }, [promptKey]);

  const defenders = legalDefenders.map((seat) => {
    const player = view.players.find((p) => p.seat === seat);
    const name = player?.name ?? `Seat ${seat + 1}`;
    const short = name.split(/\s+/)[0];
    const ambiguous = view.players.some((p) => p.seat !== seat && p.name.split(/\s+/)[0] === short);
    return {
      seat, name, life: player?.life ?? 0,
      label: compact ? (ambiguous || !player ? `Seat ${seat + 1}` : short) : name,
    };
  });

  const selectedList: RulesAttackAssignment[] = useMemo(
    () =>
      Object.entries(assignments).map(([atkStr, defender]) => ({
        attacker: Number(atkStr),
        defender,
      })),
    [assignments],
  );

  const toggleAttack = (attackerId: number, defenderSeat: Seat) => {
    setAssignments((prev) => {
      const next = { ...prev };
      if (next[attackerId] === defenderSeat) {
        delete next[attackerId];
      } else {
        next[attackerId] = defenderSeat;
      }
      return next;
    });
  };

  const assignAllTo = (defenderSeat: Seat) => {
    const next: Record<number, Seat> = {};
    for (const id of eligibleAttackers) {
      next[id] = defenderSeat;
    }
    setAssignments(next);
  };

  const sendAll = defenders.length > 0 && eligibleAttackers.length > 1 && (
    <div className="combat-quick-all">
      {defenders.map((d) => (
        <button
          key={d.seat}
          type="button"
          onClick={() => assignAllTo(d.seat)}
          title={`Send all eligible creatures at ${d.name}`}
        >
          All → {d.label}
        </button>
      ))}
    </div>
  );

  return (
    <div className="rules-dock-bar combat-attack-bar" role="region" aria-label="Declare Attackers">
      <div className="rules-dock-head">
        <div className="rules-dock-title">
          <span className="rules-dock-badge vermilion">DECLARE ATTACKERS</span>
          <strong>
            {compact ? `${eligibleAttackers.length} eligible` : `Choose attackers & defenders (${eligibleAttackers.length} eligible)`}
          </strong>
        </div>
        <div className="rules-dock-actions">
          {compact ? <BoardToggle /> : sendAll}
          {(compact || selectedList.length > 0) && (
            <button type="button" disabled={!selectedList.length} onClick={() => setAssignments({})}>
              Clear
            </button>
          )}
          <button
            type="button"
            onClick={() => {
              tableStore.setHovered(null);
              onSubmit([]);
            }}
          >
            No Attacks
          </button>
          <button
            type="button"
            className={selectedList.length > 0 ? 'warn' : 'primary'}
            disabled={compact && !selectedList.length}
            onClick={() => {
              tableStore.setHovered(null);
              if (selectedList.length > 0) sfx.attack();
              onSubmit(selectedList);
            }}
          >
            {compact ? 'Attack' : '⚔ Attack with Selected'} ({selectedList.length})
          </button>
        </div>
      </div>

      <div className="combat-creature-list">
        {compact && sendAll}
        {eligibleAttackers.map((oid) => {
          const resolved = findObjectInView(oid, view, catalog);
          const card = resolved?.card ?? null;
          const face = card ? activeFace(card, resolved?.obj.active_face ?? 0) : null;
          const thumb = faceImageUrl(face, 'small');
          const pt = resolved ? formatObjectTraits(resolved.obj, card) : null;
          const assignedDefender = assignments[oid];

          return (
            <div
              key={oid}
              className={`combat-unit-card ${assignedDefender !== undefined ? 'is-assigned' : ''}`}
              onPointerEnter={(e) => {
                if (canHoverCard(e) && card) {
                  tableStore.setHovered({
                    card,
                    activeFace: resolved?.obj.active_face ?? 0,
                    obj: resolved?.obj,
                    anchorX: e.clientX,
                  });
                }
              }}
              onPointerLeave={() => tableStore.setHovered(null)}
            >
              <div className="combat-unit-info">
                {thumb ? (
                  <img
                    className="combat-unit-thumb"
                    src={thumb}
                    alt={card?.name ?? `#${oid}`}
                    crossOrigin="anonymous"
                    draggable={false}
                  />
                ) : (
                  <span className="combat-unit-glyph">⚔</span>
                )}
                <div className="combat-unit-meta">
                  <span className="combat-unit-name">{card?.name ?? `Creature #${oid}`}</span>
                  {pt && <span className="combat-unit-pt">{pt}</span>}
                </div>
              </div>
              <div className="combat-defender-pills">
                {defenders.map((d) => {
                  const isPicked = assignedDefender === d.seat;
                  return (
                    <button
                      key={d.seat}
                      type="button"
                      className={`combat-def-pill ${isPicked ? 'is-selected' : ''}`}
                      aria-pressed={isPicked}
                      title={d.name}
                      onClick={() => toggleAttack(oid, d.seat)}
                    >
                      {isPicked && !compact ? '⚔ ' : ''}
                      {d.label} <span className="combat-life-mini">({d.life})</span>
                    </button>
                  );
                })}
              </div>
            </div>
          );
        })}
      </div>
    </div>
  );
};

/* ==================== 4. DECLARE BLOCKERS BAR ==================== */

interface DeclareBlockersBarProps {
  compact: boolean;
  incomingAttackers: number[];
  eligibleBlockers: number[];
  view: TableView;
  catalog: ReadonlyMap<number, CardRef>;
  onSubmit: (assignments: RulesBlockAssignment[]) => void;
}

const DeclareBlockersBar: React.FC<DeclareBlockersBarProps> = ({
  compact,
  incomingAttackers,
  eligibleBlockers,
  view,
  catalog,
  onSubmit,
}) => {
  const promptKey = `${incomingAttackers.join(',')}::${eligibleBlockers.join(',')}`;
  // Maps blocker object_id -> attacker object_id
  const [blocks, setBlocks] = useState<Record<number, number>>({});

  useEffect(() => {
    setBlocks({});
  }, [promptKey]);

  const blockAssignments: RulesBlockAssignment[] = useMemo(
    () =>
      Object.entries(blocks).map(([blkStr, attacker]) => ({
        blocker: Number(blkStr),
        attacker,
      })),
    [blocks],
  );

  const toggleBlock = (blockerId: number, attackerId: number) => {
    setBlocks((prev) => {
      const next = { ...prev };
      if (next[blockerId] === attackerId) {
        delete next[blockerId];
      } else {
        next[blockerId] = attackerId;
      }
      return next;
    });
  };

  return (
    <div className="rules-dock-bar combat-block-bar" role="region" aria-label="Declare Blockers">
      <div className="rules-dock-head">
        <div className="rules-dock-title">
          <span className="rules-dock-badge cobalt">DECLARE BLOCKERS</span>
          <strong>
            {compact
              ? `${incomingAttackers.length} incoming · ${eligibleBlockers.length} available`
              : `Assign blockers to incoming attackers (${incomingAttackers.length} attacking · ${eligibleBlockers.length} available blockers)`}
          </strong>
        </div>
        <div className="rules-dock-actions">
          {compact && <BoardToggle />}
          {(compact || blockAssignments.length > 0) && (
            <button type="button" disabled={!blockAssignments.length} onClick={() => setBlocks({})}>
              Clear
            </button>
          )}
          <button
            type="button"
            onClick={() => {
              tableStore.setHovered(null);
              onSubmit([]);
            }}
          >
            No Blocks
          </button>
          <button
            type="button"
            className="primary"
            disabled={compact && !blockAssignments.length}
            onClick={() => {
              tableStore.setHovered(null);
              onSubmit(blockAssignments);
            }}
          >
            {compact ? 'Block' : '🛡 Confirm Blocks'} ({blockAssignments.length})
          </button>
        </div>
      </div>

      <div className="combat-creature-list">
        {incomingAttackers.map((atkId) => {
          const resolvedAtk = findObjectInView(atkId, view, catalog);
          const atkCard = resolvedAtk?.card ?? null;
          const atkFace = atkCard ? activeFace(atkCard, resolvedAtk?.obj.active_face ?? 0) : null;
          const atkThumb = faceImageUrl(atkFace, 'small');
          const atkPt = resolvedAtk ? formatObjectTraits(resolvedAtk.obj, atkCard) : null;
          const assignedBlockersHere = eligibleBlockers.filter((bId) => blocks[bId] === atkId);

          return (
            <div
              key={atkId}
              className={`combat-unit-card is-incoming ${
                assignedBlockersHere.length > 0 ? 'is-blocked' : ''
              }`}
              onPointerEnter={(e) => {
                if (canHoverCard(e) && atkCard) {
                  tableStore.setHovered({
                    card: atkCard,
                    activeFace: resolvedAtk?.obj.active_face ?? 0,
                    obj: resolvedAtk?.obj,
                    anchorX: e.clientX,
                  });
                }
              }}
              onPointerLeave={() => tableStore.setHovered(null)}
            >
              <div className="combat-unit-info">
                {atkThumb ? (
                  <img
                    className="combat-unit-thumb"
                    src={atkThumb}
                    alt={atkCard?.name ?? `#${atkId}`}
                    crossOrigin="anonymous"
                    draggable={false}
                  />
                ) : (
                  <span className="combat-unit-glyph">⚔</span>
                )}
                <div className="combat-unit-meta">
                  <span className="combat-unit-name">
                    {atkCard?.name ?? `Attacker #${atkId}`}
                  </span>
                  <span className="combat-unit-sub">
                    {resolvedAtk?.player.name ?? 'Opponent'}
                    {atkPt ? ` · ${atkPt}` : ''}
                  </span>
                </div>
              </div>

              <div className="combat-defender-pills">
                {eligibleBlockers.length === 0 ? (
                  <span className="muted" style={{ fontSize: 11 }}>
                    No eligible blockers
                  </span>
                ) : (
                  eligibleBlockers.map((blkId) => {
                    const resolvedBlk = findObjectInView(blkId, view, catalog);
                    const blkCard = resolvedBlk?.card ?? null;
                    const blkPt = resolvedBlk ? formatObjectTraits(resolvedBlk.obj, blkCard) : null;
                    const assignedTo = blocks[blkId];
                    const isBlockingThis = assignedTo === atkId;
                    const isBlockingOther = assignedTo !== undefined && assignedTo !== atkId;

                    return (
                      <button
                        key={blkId}
                        type="button"
                        className={`combat-def-pill blocker-pill ${
                          isBlockingThis ? 'is-selected' : ''
                        } ${isBlockingOther ? 'is-other' : ''}`}
                        aria-pressed={isBlockingThis}
                        onClick={() => toggleBlock(blkId, atkId)}
                        onPointerEnter={(e) => {
                          e.stopPropagation();
                          if (canHoverCard(e) && blkCard) {
                            tableStore.setHovered({
                              card: blkCard,
                              activeFace: resolvedBlk?.obj.active_face ?? 0,
                              obj: resolvedBlk?.obj,
                              anchorX: e.clientX,
                            });
                          }
                        }}
                        title={
                          isBlockingThis
                            ? 'Click to unassign blocker'
                            : isBlockingOther
                              ? 'Currently blocking another attacker — click to reassign here'
                              : 'Click to block this attacker'
                        }
                      >
                        {isBlockingThis && !compact ? '🛡 ' : ''}
                        {blkCard?.name ?? `Blocker #${blkId}`}
                        {blkPt && <span className="combat-life-mini"> ({blkPt})</span>}
                      </button>
                    );
                  })
                )}
              </div>
            </div>
          );
        })}
      </div>
    </div>
  );
};

/* ==================== 5. CHOOSE OPTIONS MODAL ==================== */

interface ChooseOptionsModalProps {
  header: string;
  libraryTop?: React.ReactNode;
  minChoices: number;
  maxChoices: number;
  options: string[];
  promptInstanceKey?: number;
  onSubmit: (indices: number[]) => void;
}

const ChooseOptionsModal: React.FC<ChooseOptionsModalProps> = ({
  header,
  libraryTop,
  minChoices,
  maxChoices,
  options,
  promptInstanceKey = 0,
  onSubmit,
}) => {
  const promptKey = `${promptInstanceKey}::${header}::${minChoices}::${maxChoices}::${options.join('|')}`;
  const [selected, setSelected] = useState<number[]>([]);

  useEffect(() => {
    setSelected([]);
    tableStore.setHovered(null);
  }, [promptKey]);

  const toggleIndex = (idx: number) => {
    setSelected((prev) => {
      if (prev.includes(idx)) {
        return prev.filter((x) => x !== idx);
      }
      if (maxChoices === 1) {
        return [idx];
      }
      if (prev.length >= maxChoices) {
        return prev;
      }
      return [...prev, idx];
    });
  };

  const valid = selected.length >= minChoices && selected.length <= maxChoices;
  const countPrompt =
    minChoices === maxChoices
      ? `Choose exactly ${minChoices}`
      : `Choose ${minChoices} to ${maxChoices}`;

  return createPortal(
    <div className="modal-backdrop">
      <div className="modal-box rules-choice-modal" role="dialog" aria-modal="true" aria-label={header}>
        <div className="modal-header">
          <div>
            <div className="rules-lobby-eyebrow">DECISION PROMPT</div>
            <h2>{header}</h2>
          </div>
          {libraryTop}
          <span className="rules-choice-counter">
            {selected.length} / {maxChoices}
          </span>
        </div>
        <div className="modal-body">
          <p className="modal-muted-note" style={{ marginTop: 0, marginBottom: 10 }}>
            {countPrompt} option{maxChoices === 1 ? '' : 's'}.
          </p>
          <div className="rules-options-list">
            {options.map((opt, idx) => {
              const isPicked = selected.includes(idx);
              const atCap = !isPicked && maxChoices > 1 && selected.length >= maxChoices;
              return (
                <button
                  key={idx}
                  type="button"
                  disabled={atCap}
                  autoFocus={idx === 0}
                  aria-pressed={isPicked}
                  className={`rules-option-btn ${isPicked ? 'is-selected' : ''}`}
                  onClick={() => toggleIndex(idx)}
                >
                  <span className="rules-option-check">{isPicked ? (maxChoices > 1 ? String(selected.indexOf(idx) + 1) : '✓') : String(idx + 1)}</span>
                  <span className="rules-option-text">{opt}</span>
                </button>
              );
            })}
          </div>
        </div>
        <div className="modal-footer">
          <button
            type="button"
            className="primary"
            disabled={!valid}
            onClick={() => {
              const chosen = [...selected];
              setSelected([]);
              onSubmit(chosen);
            }}
          >
            Confirm Selection
          </button>
        </div>
      </div>
    </div>,
    document.body,
  );
};

/* ==================== 5B. EXTERNAL LEGAL PLAYS BAR ==================== */

export interface ExternalPlaysBarProps {
  compact: boolean;
  choices: RulesLegalChoice[];
  onTriggerCardChoices: (cardId: number, cardName: string, choices: RulesLegalChoice[]) => void;
}

export const ExternalPlaysBar: React.FC<ExternalPlaysBarProps> = ({
  compact,
  choices,
  onTriggerCardChoices,
}) => {
  const [open, setOpen] = useState(false);
  const container = useRef<HTMLDivElement>(null);
  const toggle = useRef<HTMLButtonElement>(null);
  useEffect(() => {
    if (!open) return;
    const dismiss = (event: PointerEvent) => {
      if (event.target instanceof Node && !container.current?.contains(event.target)) setOpen(false);
    };
    const escape = (event: KeyboardEvent) => {
      if (event.key === 'Escape') {
        setOpen(false);
        toggle.current?.focus();
      }
    };
    window.addEventListener('pointerdown', dismiss, true);
    window.addEventListener('keydown', escape);
    return () => {
      window.removeEventListener('pointerdown', dismiss, true);
      window.removeEventListener('keydown', escape);
    };
  }, [open]);

  const groups = useMemo(() => {
    const byCard = new Map<
      number,
      { cardId: number; cardName: string; isLand: boolean; items: RulesLegalChoice[] }
    >();
    for (const c of choices) {
      if (c.kind[0] === 'Pass') continue;
      const cid = c.kind[1].card_id;
      const name = c.kind[1].card_name;
      const isLand = c.kind[0] === 'Play_land';
      const existing = byCard.get(cid);
      if (existing) {
        existing.items.push(c);
      } else {
        byCard.set(cid, { cardId: cid, cardName: name, isLand, items: [c] });
      }
    }
    return Array.from(byCard.values());
  }, [choices]);

  if (groups.length === 0) return null;

  const panel = (
    <div className="rules-dock-bar external-plays-bar" role="region" aria-label="Additional legal plays">
      {!compact && (
        <div className="rules-dock-head">
          <div className="rules-dock-title">
            <span className="rules-dock-badge gold">OTHER LEGAL PLAYS</span>
            <span className="rules-dock-sub">Playable from Library top, Graveyard, or Exile</span>
          </div>
        </div>
      )}
      <div className="external-plays-pills">
        {groups.map((g) => (
          <button
            key={g.cardId}
            type="button"
            className="external-play-pill"
            onClick={() => {
              setOpen(false);
              onTriggerCardChoices(g.cardId, g.cardName, g.items);
            }}
          >
            <span className="external-play-kind">{g.isLand ? 'LAND' : 'PLAY'}</span>
            <span>{g.cardName}</span>
            {g.items.length > 1 && <span className="external-play-count">({g.items.length})</span>}
          </button>
        ))}
      </div>
    </div>
  );
  if (!compact) return panel;
  return (
    <div className="compact-other-plays" ref={container}>
      <button
        type="button"
        className="compact-other-toggle"
        ref={toggle}
        aria-expanded={open}
        aria-label={open ? 'Back to hand' : `Other legal plays (${groups.length})`}
        onClick={() => setOpen((value) => !value)}
      >
        {open ? '‹ Hand' : <>Other<span>Plays {groups.length}</span></>}
      </button>
      {open && panel}
    </div>
  );
};

/* ==================== 5B. OPENING HAND KEEP / MULLIGAN SHEET ==================== */

interface OpeningHandSheetProps {
  formFactor: RulesPromptOverlayProps['formFactor'];
  stage: OpeningHandStage;
  mulligansTaken: number;
  nextMulliganFree: boolean;
  canMulligan: boolean;
  bottomCount: number;
  handCardIds: number[];
  mulliganStatus: MulliganSeatStatus[];
  view: TableView;
  mySeat: Seat | null;
  catalog: ReadonlyMap<number, CardRef>;
  onSubmit: (indices: number[]) => void;
}

const OpeningHandSheet: React.FC<OpeningHandSheetProps> = ({
  formFactor,
  stage,
  mulligansTaken,
  nextMulliganFree,
  canMulligan,
  bottomCount,
  handCardIds,
  mulliganStatus,
  view,
  mySeat,
  catalog,
  onSubmit,
}) => {
  const isBottomStage = stage[0] === 'Bottom';
  const [bottomOrder, setBottomOrder] = useState<number[]>([]);
  // Press start of the current card tap, so a touch long-press (which CardTile turns into
  // an inspect zoom) is never also treated as a select / toggle on release.
  const cardPressRef = useRef<CardPress | null>(null);

  // A different player's submission must not reset an unfinished bottom order.
  useEffect(() => {
    setBottomOrder([]);
    tableStore.setHovered(null);
  }, [stage[0], mulligansTaken, handCardIds.join(',')]);

  const selfPlayer = useMemo(
    () => (mySeat !== null ? view.players.find((p) => p.seat === mySeat) ?? null : null),
    [view.players, mySeat],
  );

  const handItems = useMemo(() => {
    return handCardIds.map((oid, idx) => {
      const resolved = findObjectInView(oid, view, catalog);
      return {
        idx,
        oid,
        obj: resolved?.obj ?? null,
        card: resolved?.card ?? null,
      };
    });
  }, [handCardIds, view, catalog]);

  const commanders = selfPlayer?.command ?? [];

  const stats = useMemo(() => {
    let lands = 0;
    let spells = 0;
    let totalMv = 0;
    const colors = new Set<string>();
    const buckets = [0, 0, 0, 0, 0]; // MV <=1, 2, 3, 4, 5+
    for (const item of handItems) {
      const c = item.card;
      if (!c) continue;
      if (c.is_land) {
        lands++;
      } else {
        spells++;
        const mv = Math.max(0, Math.round(c.cmc));
        totalMv += mv;
        const b = mv <= 1 ? 0 : mv >= 5 ? 4 : mv - 1;
        buckets[b]++;
      }
      const mc = c.mana_cost || '';
      for (const pip of ['W', 'U', 'B', 'R', 'G']) {
        if (mc.includes(`{${pip}}`)) colors.add(pip);
      }
    }
    const avgMv = spells > 0 ? (totalMv / spells).toFixed(1) : '0.0';
    return { lands, spells, avgMv, colors: Array.from(colors), buckets };
  }, [handItems]);

  const nextMullSize = nextMulliganFree ? 7 : Math.max(0, handItems.length - 1);

  // Keyboard shortcuts: K = Keep, M = Mulligan, Enter = confirm bottom, Space = swallowed
  useEffect(() => {
    const onKeyDown = (e: KeyboardEvent) => {
      const target = e.target as HTMLElement | null;
      if (
        target &&
        (target.tagName === 'INPUT' || target.tagName === 'TEXTAREA' || target.isContentEditable)
      ) {
        return;
      }
      if (e.code === 'Space' || e.key === ' ') {
        e.preventDefault();
        e.stopPropagation();
        return;
      }
      const submitOnce = (indices: number[]) => {
        e.preventDefault();
        e.stopPropagation();
        // Holding M must not mulligan the next hand too.
        if (!e.repeat) onSubmit(indices);
      };
      if (!isBottomStage) {
        if (e.key === 'k' || e.key === 'K') {
          submitOnce([0]);
        } else if ((e.key === 'm' || e.key === 'M') && canMulligan) {
          submitOnce([1]);
        }
      } else if (e.key === 'Enter' && bottomOrder.length === bottomCount) {
        submitOnce(bottomOrder);
      }
    };
    window.addEventListener('keydown', onKeyDown, true);
    return () => window.removeEventListener('keydown', onKeyDown, true);
  }, [isBottomStage, canMulligan, bottomOrder, bottomCount, onSubmit]);

  const toggleBottomCard = (idx: number) => {
    setBottomOrder((prev) => {
      const pos = prev.indexOf(idx);
      if (pos >= 0) {
        return prev.filter((i) => i !== idx);
      }
      if (prev.length >= bottomCount) {
        return [...prev.slice(1), idx];
      }
      return [...prev, idx];
    });
  };

  const mulliganBadge = isBottomStage
    ? `Put ${bottomCount} on bottom`
    : mulligansTaken === 0
      ? nextMulliganFree
        ? 'Opening 7 · 1st Mulligan Free'
        : 'Opening 7'
      : `Mulligan #${mulligansTaken}${mulligansTaken === 1 && view.players.length >= 3 ? ' (Free)' : ''}`;

  const seatNameBySeat = (seat: Seat) =>
    view.players.find((p) => p.seat === seat)?.name ?? `Seat ${seat + 1}`;

  // The portal lives outside .table-shell, so carry its responsive styles with it.
  return createPortal(
    <div
      className={`modal-backdrop opening-hand-backdrop ff-${formFactor}`}
      role="dialog"
      aria-modal="true"
      aria-label="Opening Hand Decision"
    >
      <div className="opening-hand-sheet" onClick={(e) => e.stopPropagation()}>
        <div className="opening-hand-head">
          <div className="opening-hand-title-group">
            <span className="opening-hand-eyebrow">OPENING HAND</span>
            <span className="opening-hand-badge">{mulliganBadge}</span>
          </div>
          {mulliganStatus.length > 0 && (
            <div className="opening-hand-seats">
              {mulliganStatus.map((s) => {
                const isMe = mySeat !== null && s.seat === mySeat;
                const keptCount = Math.max(
                  0,
                  7 - (view.players.length >= 3 ? Math.max(0, s.mulligans_taken - 1) : s.mulligans_taken),
                );
                return (
                  <span
                    key={s.seat}
                    className={`opening-seat-chip ${s.kept ? 'is-kept' : ''} ${isMe ? 'is-me' : ''}`}
                  >
                    {isMe ? 'You' : seatNameBySeat(s.seat)}
                    {s.kept
                      ? ` ✓ ${keptCount}`
                      : s.mulligans_taken > 0
                        ? ` · M${s.mulligans_taken}`
                        : isMe
                          ? ' · deciding'
                          : ' …'}
                  </span>
                );
              })}
            </div>
          )}
        </div>

        <div className="opening-hand-summary">
          <span className="opening-summary-text">
            <strong>{stats.lands}</strong> {stats.lands === 1 ? 'land' : 'lands'} ·{' '}
            <strong>{stats.spells}</strong> {stats.spells === 1 ? 'spell' : 'spells'} · avg MV{' '}
            <strong>{stats.avgMv}</strong>
            {stats.colors.length > 0 && (
              <span className="opening-summary-colors"> · {stats.colors.join(' ')}</span>
            )}
          </span>
          {isBottomStage && (
            <span className="opening-bottom-counter">
              Select in bottom order: <strong>{bottomOrder.length} / {bottomCount}</strong>
            </span>
          )}
          <span className="opening-touch-hint">
            {isBottomStage ? 'Tap to pick · press & hold to inspect' : 'Tap a card to inspect'}
          </span>
        </div>

        <div className="opening-hand-body">
          <div className={`opening-hand-cards ${isBottomStage ? 'is-bottom-stage' : ''}`}>
            {handItems.map((item) => {
              const orderPos = bottomOrder.indexOf(item.idx);
              const isPicked = orderPos >= 0;
              return (
                <button
                  key={`${item.oid}-${item.idx}`}
                  type="button"
                  className={`opening-hand-card-slot ${isPicked ? 'is-bottom-picked' : ''}`}
                  onPointerDown={(e) => {
                    // Touch pointerleave can clear CardTile's hover before the click.
                    const hovered = tableStore.getHovered();
                    cardPressRef.current = {
                      ts: performance.now(),
                      touchLike: e.pointerType !== 'mouse',
                      wasInspecting: item.obj
                        ? hovered?.obj?.id === item.obj.id
                        : hovered?.card === item.card,
                    };
                  }}
                  onPointerCancel={() => {
                    cardPressRef.current = null;
                  }}
                  onClick={(e) => {
                    const action = classifyCardClick({
                      press: cardPressRef.current,
                      clickDetail: e.detail,
                      nowMs: performance.now(),
                    });
                    cardPressRef.current = null;
                    // Touch long-press already opened the inspect zoom (CardTile); don't also act.
                    if (action === 'ignore') {
                      return;
                    }
                    if (isBottomStage) {
                      toggleBottomCard(item.idx);
                    } else if (item.card) {
                      // Touch: tap again to dismiss the zoom; tap another card to switch to it.
                      tableStore.setHovered(
                        action === 'dismiss'
                          ? null
                          : {
                              card: item.card,
                              activeFace: item.obj?.active_face ?? 0,
                              obj: item.obj ?? undefined,
                              anchorX: e.clientX,
                            },
                      );
                    }
                  }}
                  aria-pressed={isBottomStage ? isPicked : undefined}
                >
                  <CardTile
                    obj={item.obj ?? undefined}
                    card={item.card}
                    catalog={catalog}
                    size="fill"
                    imageTier="normal"
                    enableSpringTap={false}
                    dimmed={isBottomStage && isPicked}
                  />
                  {isBottomStage && isPicked && (
                    <span className="opening-bottom-ribbon">BOTTOM {orderPos + 1}</span>
                  )}
                </button>
              );
            })}
          </div>

          {commanders.length > 0 && (
            <div className="opening-hand-cmdr">
              <span className="opening-cmdr-label">{commanders.length === 1 ? 'Commander' : 'Commanders'}</span>
              <span className="opening-cmdr-names">
                {commanders.map((obj) => resolveCard(obj, catalog)?.name).filter(Boolean).join(' & ')}
              </span>
              <div className="opening-cmdr-cards">
                {commanders.map((obj) => {
                  const card = resolveCard(obj, catalog);
                  return card && (
                    <div key={obj.id} className="opening-cmdr-tile" title={card.name}>
                      <CardTile
                        obj={obj}
                        card={card}
                        catalog={catalog}
                        size="fill"
                        imageTier="normal"
                        enableSpringTap={false}
                      />
                    </div>
                  );
                })}
              </div>
            </div>
          )}
        </div>

        <div className="opening-hand-footer">
          {!isBottomStage ? (
            <>
              <button
                type="button"
                className="primary opening-btn-keep"
                onClick={() => onSubmit([0])}
              >
                Keep {handItems.length}
                <span className="opening-kbd-hint">K</span>
              </button>
              {canMulligan && (
                <button
                  type="button"
                  className="opening-btn-mull"
                  onClick={() => onSubmit([1])}
                >
                  {nextMulliganFree
                    ? 'Mulligan (free)'
                    : `Mulligan to ${nextMullSize}`}
                  <span className="opening-kbd-hint">M</span>
                </button>
              )}
            </>
          ) : (
            <button
              type="button"
              className="primary opening-btn-keep"
              disabled={bottomOrder.length !== bottomCount}
              onClick={() => onSubmit(bottomOrder)}
            >
              Put {bottomCount} on bottom
            </button>
          )}
        </div>
      </div>
    </div>,
    document.body,
  );
};

/* ==================== 6. UNIFIED RULES PROMPT BAR ==================== */

export interface RulesPromptOverlayProps {
  formFactor: 'desktop' | 'compact-wide' | 'compact-portrait';
  prompt: RulesPrompt | null;
  view: TableView;
  viewVersion?: number;
  mySeat?: Seat | null;
  mulliganStatus?: MulliganSeatStatus[];
  catalog: ReadonlyMap<number, CardRef>;
  onRulesAction: (action: RulesAction) => void;
}

export const RulesPromptOverlay: React.FC<RulesPromptOverlayProps> = ({
  formFactor,
  prompt,
  view,
  viewVersion = 0,
  mySeat = null,
  mulliganStatus = [],
  catalog,
  onRulesAction,
}) => {
  if (prompt && prompt[0] === 'Opening_hand') {
    const p = prompt[1];
    return (
      <OpeningHandSheet
        formFactor={formFactor}
        stage={p.stage}
        mulligansTaken={p.mulligans_taken}
        nextMulliganFree={p.next_mulligan_free}
        canMulligan={p.can_mulligan}
        bottomCount={p.bottom_count}
        handCardIds={p.hand_card_ids}
        mulliganStatus={mulliganStatus}
        view={view}
        mySeat={mySeat}
        catalog={catalog}
        onSubmit={(indices) => onRulesAction(['Choose_option_indices', { indices }])}
      />
    );
  }

  if (mulliganStatus.length > 0 && (!prompt || prompt[0] === 'Priority')) {
    const waiting = mulliganStatus.find((s) => !s.kept && s.seat === view.priority);
    if (waiting && waiting.seat !== mySeat) {
      const name = view.players.find((p) => p.seat === waiting.seat)?.name ?? `Seat ${waiting.seat + 1}`;
      return (
        <div className="opening-waiting-pill" role="status">
          <span>Opening hands · Waiting for {name}…</span>
        </div>
      );
    }
  }

  if (!prompt || prompt[0] === 'Priority') return null;

  if (prompt[0] === 'Declare_attackers') {
    return (
      <DeclareAttackersBar
        compact={formFactor !== 'desktop'}
        eligibleAttackers={prompt[1].eligible_attackers}
        legalDefenders={prompt[1].legal_defenders}
        view={view}
        catalog={catalog}
        onSubmit={(assignments) => onRulesAction(['Declare_attackers', { assignments }])}
      />
    );
  }

  if (prompt[0] === 'Declare_blockers') {
    return (
      <DeclareBlockersBar
        compact={formFactor !== 'desktop'}
        incomingAttackers={prompt[1].incoming_attackers}
        eligibleBlockers={prompt[1].eligible_blockers}
        view={view}
        catalog={catalog}
        onSubmit={(assignments) => onRulesAction(['Declare_blockers', { assignments }])}
      />
    );
  }

  if (prompt[0] === 'Choose_options') {
    // A one-shot look may last only while this modal covers the board.
    const player = view.players.find(p => p.seat === mySeat);
    const top = view.library_view?.seat === mySeat ? view.library_view.cards[0]?.card : null;
    return (
      <ChooseOptionsModal
        header={prompt[1].header}
        libraryTop={player && top && <LibraryTop player={player} card={top} isSelf compact />}
        minChoices={prompt[1].min_choices}
        maxChoices={prompt[1].max_choices}
        options={visibleTokenOptions(prompt[1].options, view, catalog)}
        promptInstanceKey={viewVersion}
        onSubmit={(indices) => onRulesAction(['Choose_option_indices', { indices }])}
      />
    );
  }

  return null;
};

/* ==================== 7. GAME OVER BANNER ==================== */

export interface GameOverBannerProps {
  winner: Seat | null;
  reason: string;
  players: PlayerView[];
  mySeat: Seat | null;
  onReturnToLobby?: () => void;
  onSwitchToManual?: () => void;
}

export const GameOverBanner: React.FC<GameOverBannerProps> = ({
  winner,
  reason,
  players,
  mySeat,
  onReturnToLobby,
  onSwitchToManual,
}) => {
  const [collapsed, setCollapsed] = useState(false);
  const winnerPlayer = winner !== null ? players.find((p) => p.seat === winner) : null;
  const didIWin = winner !== null && mySeat !== null && winner === mySeat;

  if (collapsed) {
    return (
      <div className="game-over-mini-bar">
        <span>
          <strong>Game Over:</strong>{' '}
          {winnerPlayer ? `${winnerPlayer.name} wins` : 'Game finished'} — {reason}
        </span>
        <button type="button" onClick={() => setCollapsed(false)}>
          Show Details
        </button>
      </div>
    );
  }

  return (
    <div className="game-over-banner" role="status">
      <div className="game-over-main">
        <span className="game-over-emblem" aria-hidden="true">
          {didIWin ? '★' : '❖'}
        </span>
        <div>
          <div className="game-over-eyebrow">
            {didIWin ? 'VICTORY · GAME COMPLETE' : 'GAME COMPLETE'}
          </div>
          <div className="game-over-title">
            {winnerPlayer
              ? `${winnerPlayer.name} wins the pod!`
              : winner !== null
                ? `Seat ${winner + 1} wins the pod!`
                : 'Game ended in a draw'}
          </div>
          <div className="game-over-reason">{reason}</div>
        </div>
      </div>
      <div className="game-over-actions">
        {onReturnToLobby && (
          <button type="button" className="primary" onClick={onReturnToLobby}>
            Back to Rules Lobby
          </button>
        )}
        {onSwitchToManual && (
          <button type="button" onClick={onSwitchToManual}>
            Manual Sandbox
          </button>
        )}
        <button type="button" onClick={() => setCollapsed(true)}>
          Inspect Board
        </button>
      </div>
    </div>
  );
};
