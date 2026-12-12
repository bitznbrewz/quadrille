import React, { useRef, useState } from 'react';
import {
  CardRef,
  Command,
  PlayerView,
  Position,
  Seat,
  VisibleObject,
  cmd,
} from '../protocol';
import { CardTile } from './CardTile';
import { ContextMenuTarget } from './ContextMenu';

interface PlayerAreaProps {
  player: PlayerView;
  isSelf: boolean;
  isActiveTurn: boolean;
  hasPriority: boolean;
  mySeat: Seat | null;
  selectedObjectId: number | null;
  optimisticPositions: Record<number, Position>;
  pendingPickMode: 'none' | 'attach' | 'arrow';
  onSelectObject: (id: number) => void;
  onCommand: (c: Command) => void;
  onOpenContextMenu: (e: React.MouseEvent, target: ContextMenuTarget) => void;
  onHover: (item: { card: CardRef; activeFace: number; obj?: VisibleObject } | null) => void;
  onOpenPile: (seat: Seat, pile: 'graveyard' | 'exile' | 'command') => void;
  onOpenPlayerDetails: (seat: Seat) => void;
  onPickTargetObject: (objectId: number) => void;
  onPickTargetPlayer: (seat: Seat) => void;
  onOptimisticMove: (objectId: number, pos: Position) => void;
}

export const PlayerArea: React.FC<PlayerAreaProps> = ({
  player,
  isSelf,
  isActiveTurn,
  hasPriority,
  mySeat,
  selectedObjectId,
  optimisticPositions,
  pendingPickMode,
  onSelectObject,
  onCommand,
  onOpenContextMenu,
  onHover,
  onOpenPile,
  onOpenPlayerDetails,
  onPickTargetObject,
  onPickTargetPlayer,
  onOptimisticMove,
}) => {
  const bfRef = useRef<HTMLDivElement | null>(null);
  const [dropZoneHover, setDropZoneHover] = useState<string | null>(null);
  const canAct = mySeat !== null;

  const autoPassLabel =
    player.auto_pass[0] === 'Off'
      ? null
      : player.auto_pass[0] === 'Until_stack_changes'
        ? 'AP: Stack'
        : player.auto_pass[0] === 'Until_end_of_turn'
          ? 'AP: EoT'
          : 'AP: Next Turn';

  const maxCmdrDmg = player.commander_damage.reduce((m, e) => Math.max(m, e.damage), 0);
  const counterEntries = Object.entries(player.counters);

  const handleBattlefieldDragOver = (e: React.DragEvent) => {
    if (!canAct) return;
    e.preventDefault();
    setDropZoneHover('bf');
  };

  const handleBattlefieldDrop = (e: React.DragEvent) => {
    e.preventDefault();
    setDropZoneHover(null);
    if (!canAct || !bfRef.current) return;
    const rawId = e.dataTransfer.getData('application/x-quadrille-object-id');
    const sourceZone = e.dataTransfer.getData('application/x-quadrille-source-zone');
    if (!rawId) return;
    const objectId = parseInt(rawId, 10);
    if (Number.isNaN(objectId)) return;

    const rect = bfRef.current.getBoundingClientRect();
    const x = Math.max(0, Math.min(90, ((e.clientX - rect.left - 42) / Math.max(1, rect.width)) * 100));
    const y = Math.max(0, Math.min(82, ((e.clientY - rect.top - 58) / Math.max(1, rect.height)) * 100));
    const pos: Position = { x: Math.round(x * 10) / 10, y: Math.round(y * 10) / 10 };

    onOptimisticMove(objectId, pos);
    if (sourceZone === `Battlefield:${player.seat}`) {
      onCommand(cmd.movePosition(objectId, pos));
    } else {
      onCommand(cmd.moveObject(objectId, ['Battlefield', { seat: player.seat, position: pos }], null));
    }
  };

  const handlePileDrop = (e: React.DragEvent, destKind: 'library_top' | 'graveyard' | 'exile' | 'command') => {
    e.preventDefault();
    setDropZoneHover(null);
    if (!canAct) return;
    const rawId = e.dataTransfer.getData('application/x-quadrille-object-id');
    if (!rawId) return;
    const objectId = parseInt(rawId, 10);
    if (Number.isNaN(objectId)) return;
    if (destKind === 'library_top') {
      onCommand(cmd.moveObject(objectId, ['Library_top', player.seat]));
    } else if (destKind === 'graveyard') {
      onCommand(cmd.moveObject(objectId, ['Graveyard', player.seat]));
    } else if (destKind === 'exile') {
      onCommand(cmd.moveObject(objectId, ['Exile', player.seat]));
    } else {
      onCommand(cmd.moveObject(objectId, ['Command', player.seat]));
    }
  };

  const areaClasses = ['player-area'];
  if (isSelf) areaClasses.push('is-self');
  if (isActiveTurn) areaClasses.push('is-active-turn');
  if (hasPriority) areaClasses.push('has-priority');

  const topGy = player.graveyard[0];
  const topExile = player.exile[player.exile.length - 1];

  return (
    <div className={areaClasses.join(' ')}>
      <div
        className="player-header"
        data-arrow-anchor={`player:${player.seat}`}
        onClick={() => {
          if (pendingPickMode === 'arrow') onPickTargetPlayer(player.seat);
        }}
        style={pendingPickMode === 'arrow' ? { cursor: 'crosshair', outline: '1px dashed #f59e0b' } : undefined}
      >
        <div className="player-name">
          <span>{player.name}</span>
          {isSelf && <span style={{ color: '#38bdf8', fontSize: 11 }}>(You)</span>}
          {isActiveTurn && <span className="tag turn">Active</span>}
          {hasPriority && <span className="tag prio">Priority</span>}
          {autoPassLabel && <span className="tag autopass">{autoPassLabel}</span>}
        </div>

        <div className="life-box" onClick={(e) => e.stopPropagation()}>
          {canAct && (
            <>
              <button className="life-btn" onClick={() => onCommand(cmd.adjustLife(player.seat, -5))}>
                -5
              </button>
              <button className="life-btn" onClick={() => onCommand(cmd.adjustLife(player.seat, -1))}>
                -1
              </button>
            </>
          )}
          <span
            className={`life-val ${player.life <= 0 ? 'danger' : ''}`}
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
              <button className="life-btn" onClick={() => onCommand(cmd.adjustLife(player.seat, 1))}>
                +1
              </button>
              <button className="life-btn" onClick={() => onCommand(cmd.adjustLife(player.seat, 5))}>
                +5
              </button>
            </>
          )}
        </div>

        <div className="player-counters" onClick={(e) => e.stopPropagation()}>
          <button
            className="counter-chip"
            onClick={() => onOpenPlayerDetails(player.seat)}
            title="Commander damage & player counters"
          >
            Cmdr Dmg{maxCmdrDmg > 0 ? `: ${maxCmdrDmg}` : ''}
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
            <span className="counter-chip" style={{ cursor: 'default' }}>
              Hand: {player.hand_count}
            </span>
          )}
          {player.commander_casts.map((c) => (
            <span key={c.commander_name} className="counter-chip" title="Commander cast count (tax = +2 per cast)">
              Tax +{c.count * 2}
            </span>
          ))}
        </div>
      </div>

      <div className="player-body">
        <div
          ref={bfRef}
          className={`battlefield-canvas ${dropZoneHover === 'bf' ? 'drop-hover' : ''}`}
          onDragOver={handleBattlefieldDragOver}
          onDragLeave={() => setDropZoneHover(null)}
          onDrop={handleBattlefieldDrop}
        >
          <div className="bf-row-divider" />
          {player.battlefield.map((obj) => {
            const pos = optimisticPositions[obj.id] ?? obj.position;
            return (
              <div
                key={obj.id}
                className="bf-card-anchor"
                style={{ left: `${pos.x}%`, top: `${pos.y}%` }}
              >
                <CardTile
                  obj={obj}
                  size={isSelf ? 'normal' : 'compact'}
                  selected={selectedObjectId === obj.id}
                  draggable={canAct}
                  arrowAnchorId={`obj:${obj.id}`}
                  onHover={onHover}
                  onDragStart={(e) => {
                    e.dataTransfer.setData('application/x-quadrille-object-id', String(obj.id));
                    e.dataTransfer.setData('application/x-quadrille-source-zone', `Battlefield:${player.seat}`);
                    e.dataTransfer.effectAllowed = 'move';
                  }}
                  onClick={(e) => {
                    e.stopPropagation();
                    if (pendingPickMode !== 'none') {
                      onPickTargetObject(obj.id);
                      return;
                    }
                    onSelectObject(obj.id);
                    if (canAct) {
                      onCommand(obj.tapped ? cmd.untap(obj.id) : cmd.tap(obj.id));
                    }
                  }}
                  onContextMenu={(e) => {
                    e.preventDefault();
                    e.stopPropagation();
                    onOpenContextMenu(e, { kind: 'object', obj });
                  }}
                />
              </div>
            );
          })}
        </div>

        <div className="zone-piles">
          <div
            className={`zone-pile ${dropZoneHover === 'lib' ? 'drop-hover' : ''}`}
            onClick={() => {
              if (isSelf && canAct) onCommand(cmd.draw(player.seat, 1));
            }}
            onContextMenu={(e) => {
              e.preventDefault();
              onOpenContextMenu(e, { kind: 'library', seat: player.seat, isSelf });
            }}
            onDragOver={(e) => {
              if (!canAct) return;
              e.preventDefault();
              setDropZoneHover('lib');
            }}
            onDragLeave={() => setDropZoneHover(null)}
            onDrop={(e) => handlePileDrop(e, 'library_top')}
            title={isSelf ? 'Click to draw 1 • Right-click for shuffle/mill/look/search/mulligan' : 'Right-click to shuffle or mill'}
          >
            <div className="zone-pile-title">
              <span>Lib</span>
              <span className="zone-pile-count">{player.library_count}</span>
            </div>
            <div className="zone-pile-sub">{isSelf ? 'Click: Draw' : 'Right-click'}</div>
          </div>

          <div
            className={`zone-pile ${dropZoneHover === 'gy' ? 'drop-hover' : ''}`}
            onClick={() => onOpenPile(player.seat, 'graveyard')}
            onDragOver={(e) => {
              if (!canAct) return;
              e.preventDefault();
              setDropZoneHover('gy');
            }}
            onDragLeave={() => setDropZoneHover(null)}
            onDrop={(e) => handlePileDrop(e, 'graveyard')}
          >
            <div className="zone-pile-title">
              <span>GY</span>
              <span className="zone-pile-count">{player.graveyard.length}</span>
            </div>
            {topGy && <div className="zone-pile-sub">{topGy.card?.name ?? 'Face-down'}</div>}
          </div>

          <div
            className={`zone-pile ${dropZoneHover === 'exile' ? 'drop-hover' : ''}`}
            onClick={() => onOpenPile(player.seat, 'exile')}
            onDragOver={(e) => {
              if (!canAct) return;
              e.preventDefault();
              setDropZoneHover('exile');
            }}
            onDragLeave={() => setDropZoneHover(null)}
            onDrop={(e) => handlePileDrop(e, 'exile')}
          >
            <div className="zone-pile-title">
              <span>Exile</span>
              <span className="zone-pile-count">{player.exile.length}</span>
            </div>
            {topExile && <div className="zone-pile-sub">{topExile.card?.name ?? 'Face-down'}</div>}
          </div>

          <div
            className={`zone-pile ${dropZoneHover === 'cmd' ? 'drop-hover' : ''}`}
            onClick={() => onOpenPile(player.seat, 'command')}
            onDragOver={(e) => {
              if (!canAct) return;
              e.preventDefault();
              setDropZoneHover('cmd');
            }}
            onDragLeave={() => setDropZoneHover(null)}
            onDrop={(e) => handlePileDrop(e, 'command')}
          >
            <div className="zone-pile-title">
              <span>Cmd</span>
              <span className="zone-pile-count">{player.command.length}</span>
            </div>
            {player.command[0] && (
              <div
                className="zone-pile-sub"
                draggable={canAct}
                onDragStart={(e) => {
                  e.stopPropagation();
                  e.dataTransfer.setData('application/x-quadrille-object-id', String(player.command[0].id));
                  e.dataTransfer.setData('application/x-quadrille-source-zone', `Command:${player.seat}`);
                }}
                onContextMenu={(e) => {
                  e.preventDefault();
                  e.stopPropagation();
                  onOpenContextMenu(e, { kind: 'object', obj: player.command[0] });
                }}
              >
                {player.command[0].card?.name}
              </div>
            )}
          </div>
        </div>
      </div>

      {!isSelf && player.revealed_hand_cards.length > 0 && (
        <div className="revealed-strip">
          <strong>Revealed hand:</strong>
          {player.revealed_hand_cards.map((c, idx) => (
            <span
              key={`${c.name}-${idx}`}
              className="counter-chip"
              onMouseEnter={() => onHover({ card: c, activeFace: 0 })}
              onMouseLeave={() => onHover(null)}
            >
              {c.name}
            </span>
          ))}
        </div>
      )}
    </div>
  );
};
