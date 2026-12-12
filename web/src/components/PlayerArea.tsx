import React, { useEffect, useMemo, useRef } from 'react';
import {
  BotControlAction,
  BotSeatInfo,
  CardRef,
  Command,
  PlayerView,
  Seat,
  cmd,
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

const SEAT_ACCENTS = ['#34d399', '#e8d6a8', '#38bdf8', '#c084fc', '#fb7185', '#fbbf24'];

export interface PlayerAreaProps {
  player: PlayerView;
  allPlayers: PlayerView[];
  catalog: ReadonlyMap<number, CardRef>;
  botInfo?: BotSeatInfo;
  isSelf: boolean;
  isActiveTurn: boolean;
  hasPriority: boolean;
  mySeat: Seat | null;
  pendingPickMode: 'none' | 'attach' | 'arrow';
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

    const areaClasses = ['player-area'];
    if (isSelf) areaClasses.push('is-self');
    if (isActiveTurn) areaClasses.push('is-active-turn');
    if (hasPriority) areaClasses.push('has-priority');

    const topGy = player.graveyard[0];
    const topGyCard = resolveCard(topGy, catalog);
    const topExile = player.exile[player.exile.length - 1];
    const topExileCard = resolveCard(topExile, catalog);
    const firstCmdr = player.command[0];
    const firstCmdrCard = resolveCard(firstCmdr, catalog);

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
      <div
        className={areaClasses.join(' ')}
        style={{ ['--seat-accent' as string]: accentColor }}
      >
        <div
          className={`player-header ${pendingPickMode === 'arrow' ? 'pick-target' : ''}`}
          data-arrow-anchor={`player:${player.seat}`}
          onClick={() => {
            if (pendingPickMode === 'arrow') onPickTargetPlayer(player.seat);
          }}
        >
          <div className="player-name">
            <span className="seat-pip" style={{ background: accentColor, boxShadow: `0 0 8px ${accentColor}` }} />
            <span className="player-name-text">{player.name}</span>
            {isSelf && <span className="tag self">You</span>}
            {botInfo && (
              <>
                <span
                  className={`tag bot ${botInfo.paused ? 'paused' : ''}`}
                  title={`${botInfo.deck_name} — ${botInfo.status}`}
                >
                  BOT · {botInfo.persona[0]} · {botInfo.engine[0] === 'Sparky_llm' ? 'Sparky' : 'Heuristic'}
                </span>
                {botInfo.status.includes('Thinking') && (
                  <span className="tag bot-thinking">Thinking…</span>
                )}
                {botInfo.status.includes('fallback') && (
                  <span className="tag bot-fallback" title={botInfo.status}>Fallback</span>
                )}
                {botInfo.paused && <span className="tag bot-paused">Paused</span>}
                {canControlBot && onControlBot && (
                  <span className="bot-controls" onClick={(e) => e.stopPropagation()}>
                    <button
                      className="bot-ctrl-btn"
                      title={botInfo.paused ? 'Resume bot' : 'Pause bot (take over or Undo)'}
                      onClick={() => onControlBot(player.seat, botInfo.paused ? ['Resume'] : ['Pause'])}
                    >
                      {botInfo.paused ? '▶' : '⏸'}
                    </button>
                    <button
                      className="bot-ctrl-btn danger"
                      title="Disconnect bot from this seat"
                      onClick={() => onControlBot(player.seat, ['Remove'])}
                    >
                      ✕
                    </button>
                  </span>
                )}
              </>
            )}
            {isActiveTurn && <span className="tag turn">Turn</span>}
            {hasPriority && <span className="tag prio">Priority</span>}
            {autoPassLabel && <span className="tag autopass">{autoPassLabel}</span>}
          </div>

          <div className="life-dial" onClick={(e) => e.stopPropagation()}>
            {canAct && (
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
              className={`life-val ${player.life <= 10 ? 'low' : ''} ${player.life <= 0 ? 'danger' : ''}`}
              title="Click to set exact life total"
              onClick={() => {
                if (!canAct) return;
                const str = window.prompt(`Set ${player.name}'s life total:`, String(player.life));
                if (str !== null) {
                  const n = parseInt(str, 10);
                  if (!Number.isNaN(n)) onCommand(cmd.setLife(player.seat, n));
                }
              }}
            >
              {player.life}
            </span>
            {canAct && (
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

            {/* Floating Life Delta Popups (-3 / +2) */}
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
            <button
              className={`counter-chip ${maxCmdrDmg >= 15 ? 'warn-chip' : ''}`}
              onClick={() => onOpenPlayerDetails(player.seat)}
              title="Commander damage & player counters"
            >
              Cmdr{maxCmdrDmg > 0 ? `: ${maxCmdrDmg}` : ''}
            </button>
            {counterEntries.map(([k, v]) => (
              <button
                key={k}
                className="counter-chip"
                onClick={() => onOpenPlayerDetails(player.seat)}
              >
                {k}: {v}
              </button>
            ))}
            {!isSelf && (
              <span className="counter-chip static-chip" title="Cards in hand">
                ✋ {player.hand_count}
              </span>
            )}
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
            {isSelf && canAct && (
              <>
                <button
                  className="mini-hud-btn"
                  onClick={handleTidyBoard}
                  title="Auto-Lanes: organize creatures, artifacts/enchantments, and lands cleanly"
                >
                  ✦ Tidy Board
                </button>
                <button
                  className={`mini-hud-btn ${ui.autoStackIdentical ? 'active' : ''}`}
                  onClick={() => tableStore.setAutoStackIdentical(!ui.autoStackIdentical)}
                  title="Auto-group identical untapped tokens & basic lands with ×N badge"
                >
                  ×N Stack
                </button>
              </>
            )}
            {!isSelf && (
              <button
                className="mini-hud-btn focus-btn"
                onClick={() => tableStore.setFocusedOpponent(player.seat)}
                title={`Expand ${player.name}'s battlefield for close inspection`}
              >
                ⤢ Focus
              </button>
            )}
          </div>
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
            pendingPickMode={pendingPickMode}
            onCommand={onCommand}
            onOpenContextMenu={onOpenContextMenu}
            onPickTargetObject={onPickTargetObject}
          />

          <div className="zone-piles">
            <div
              className={`zone-pile ${drag?.activeDropZone === `library:${player.seat}` ? 'drop-hover' : ''}`}
              data-drop-zone={`library:${player.seat}`}
              onClick={() => {
                if (isSelf && canAct) {
                  sfx.draw();
                  onCommand(cmd.draw(player.seat, 1));
                }
              }}
              onContextMenu={(e) => {
                e.preventDefault();
                onOpenContextMenu(e, { kind: 'library', seat: player.seat, isSelf });
              }}
              title={
                isSelf
                  ? 'Click to draw 1 • Right-click for shuffle/mill/look/search/mulligan'
                  : 'Right-click to shuffle or mill'
              }
            >
              <div className="zone-pile-title">
                <span>Lib</span>
                <span className="zone-pile-count">{player.library_count}</span>
              </div>
              <div className="zone-pile-sub">{isSelf ? 'Draw' : 'Menu'}</div>
            </div>

            <div
              className={`zone-pile ${drag?.activeDropZone === `graveyard:${player.seat}` ? 'drop-hover' : ''}`}
              data-drop-zone={`graveyard:${player.seat}`}
              onClick={() => onOpenPile(player.seat, 'graveyard')}
            >
              <div className="zone-pile-title">
                <span>GY</span>
                <span className="zone-pile-count">{player.graveyard.length}</span>
              </div>
              {topGy && <div className="zone-pile-sub">{topGyCard?.name ?? 'Face-down'}</div>}
            </div>

            <div
              className={`zone-pile ${drag?.activeDropZone === `exile:${player.seat}` ? 'drop-hover' : ''}`}
              data-drop-zone={`exile:${player.seat}`}
              onClick={() => onOpenPile(player.seat, 'exile')}
            >
              <div className="zone-pile-title">
                <span>Exile</span>
                <span className="zone-pile-count">{player.exile.length}</span>
              </div>
              {topExile && <div className="zone-pile-sub">{topExileCard?.name ?? 'Face-down'}</div>}
            </div>

            <div
              className={`zone-pile cmd-pile ${drag?.activeDropZone === `command:${player.seat}` ? 'drop-hover' : ''}`}
              data-drop-zone={`command:${player.seat}`}
              onClick={() => onOpenPile(player.seat, 'command')}
            >
              <div className="zone-pile-title">
                <span>Cmd</span>
                <span className="zone-pile-count">{player.command.length}</span>
              </div>
              {firstCmdr && (
                <div
                  className="zone-pile-sub cmd-drag-handle"
                  title="Drag to stack/battlefield • Double-click to cast • Click to open pile • Right-click for actions"
                  onClick={(e) => {
                    e.stopPropagation();
                    if (!canAct) {
                      onOpenPile(player.seat, 'command');
                    }
                  }}
                  onPointerEnter={(e) => {
                    if (firstCmdrCard) {
                      tableStore.setHovered({
                        card: firstCmdrCard,
                        activeFace: firstCmdr.active_face,
                        obj: firstCmdr,
                        anchorX: e.clientX,
                      });
                    }
                  }}
                  onPointerLeave={() => tableStore.setHovered(null)}
                  onPointerDown={(e) => {
                    if (!canAct) return;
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
                  {firstCmdrCard?.name ?? 'Commander'}
                </div>
              )}
            </div>
          </div>
        </div>

        {!isSelf && player.revealed_hand_cards.length > 0 && (
          <div className="revealed-strip">
            <strong>Revealed:</strong>
            {player.revealed_hand_cards.map((c, idx) => (
              <span
                key={`${c.name}-${idx}`}
                className="counter-chip"
                onPointerEnter={(e) =>
                  tableStore.setHovered({ card: c, activeFace: 0, anchorX: e.clientX })
                }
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
