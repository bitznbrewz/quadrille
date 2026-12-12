import React from 'react';
import {
  ALL_STEPS,
  ArrowSource,
  AutoPassMode,
  CardRef,
  Command,
  PlayerView,
  Seat,
  StepName,
  TableView,
  Target,
  activeFace,
  cmd,
  faceImageUrl,
  resolveCard,
} from '../protocol';
import { tableStore, useDragMeta } from '../store/tableStore';
import { ContextMenuTarget } from './ContextMenu';

interface TurnSkeletonBarProps {
  view: TableView;
  catalog: ReadonlyMap<number, CardRef>;
  mySeat: Seat | null;
  selfPlayer: PlayerView | null;
  onCommand: (c: Command) => number;
  onOpenStackModal: () => void;
  onOpenContextMenu: (e: React.MouseEvent, target: ContextMenuTarget) => void;
  onStartArrow: (source: ArrowSource, label: string) => void;
}

function describeTarget(target: Target, view: TableView, catalog: ReadonlyMap<number, CardRef>): string {
  if (target[0] === 'Player') {
    const p = view.players.find((pl) => pl.seat === target[1]);
    return p ? p.name : `Seat ${target[1] + 1}`;
  }
  const oid = target[1];
  for (const p of view.players) {
    const found =
      p.battlefield.find((o) => o.id === oid) ??
      p.graveyard.find((o) => o.id === oid) ??
      p.exile.find((o) => o.id === oid) ??
      p.command.find((o) => o.id === oid);
    if (found) {
      return resolveCard(found, catalog)?.name ?? `#${oid}`;
    }
  }
  for (const st of view.stack) {
    if (st.kind[0] === 'Card' && st.kind[1] === oid) {
      return st.label;
    }
  }
  return `#${oid}`;
}

export const TurnSkeletonBar: React.FC<TurnSkeletonBarProps> = React.memo(
  ({
    view,
    catalog,
    mySeat,
    selfPlayer,
    onCommand,
    onOpenStackModal,
    onOpenContextMenu,
    onStartArrow,
  }) => {
    const drag = useDragMeta();
    const canAct = mySeat !== null;
    const activePlayer = view.players.find((p) => p.seat === view.active_player);
    const priorityPlayer =
      view.priority !== null ? view.players.find((p) => p.seat === view.priority) : null;
    const isMyPriority = mySeat !== null && view.priority === mySeat;
    const currentStep: StepName = view.step[0];
    const myAutoPass = selfPlayer?.auto_pass[0] ?? 'Off';
    const isStackDropActive = drag?.activeDropZone === 'stack';

    const handleAutoPassChange = (val: string) => {
      const mode: AutoPassMode =
        val === 'Until_stack_changes'
          ? ['Until_stack_changes']
          : val === 'Until_end_of_turn'
            ? ['Until_end_of_turn']
            : val === 'Until_my_next_turn'
              ? ['Until_my_next_turn']
              : ['Off'];
      onCommand(cmd.setAutoPass(mode));
    };

    const targetedObjectIds = new Set<number>();
    for (const st of view.stack) {
      for (const t of st.targets) {
        if (t[0] === 'Object') targetedObjectIds.add(t[1]);
      }
    }
    for (const arr of view.arrows) {
      if (arr.target[0] === 'Object') targetedObjectIds.add(arr.target[1]);
    }

    return (
      <div className="arena-mid-ribbon">
        <div className="center-bar">
          <div className="turn-emblem">
            <span className="turn-num">T{view.turn_number}</span>
            <span className="turn-sep">·</span>
            <span className="turn-active-name">{activePlayer?.name ?? '—'}</span>
          </div>

          <div className="step-strip" title="Click any step to jump manually">
            {ALL_STEPS.map((st) => (
              <button
                key={st.key}
                className={`step-chip ${currentStep === st.key ? 'active' : ''}`}
                disabled={!canAct}
                title={st.label}
                onClick={() => onCommand(cmd.setStep([st.key]))}
              >
                {currentStep === st.key && <span className="step-dot" />}
                {st.short}
              </button>
            ))}
          </div>

          {canAct && (
            <div className="topbar-group">
              <select
                value={myAutoPass}
                onChange={(e) => handleAutoPassChange(e.target.value)}
                className="autopass-select"
                title="Auto-pass priority setting (automatically stops if an opponent adds to the stack)"
              >
                <option value="Off">Auto-pass: Off</option>
                <option value="Until_stack_changes">AP: Stack changes</option>
                <option value="Until_end_of_turn">AP: End of turn</option>
                <option value="Until_my_next_turn">AP: My next turn</option>
              </select>
              <button onClick={() => onCommand(cmd.nextStep())} title="Shortcut: N">
                Next
              </button>
              <button onClick={() => onCommand(cmd.endTurn())} title="Shortcut: E">
                End Turn
              </button>
            </div>
          )}
        </div>

        {/* Co-Located Center Horizon: LIFO Stack + Priority Command Lockup */}
        <div className="stack-priority-lockup">
          <div
            className={`stack-strip ${isStackDropActive ? 'drop-target-active' : ''} ${
              view.stack.length > 0 ? 'has-items' : ''
            }`}
            data-drop-zone="stack"
          >
            <div className="stack-head-badge">
              <span className="stack-head-title">STACK</span>
              <span className="stack-head-count">{view.stack.length}</span>
            </div>

            {canAct && (
              <button className="stack-pill-btn" onClick={onOpenStackModal}>
                + Trigger
              </button>
            )}

            {view.stack.length === 0 ? (
              <span className="stack-empty-msg">
                {isStackDropActive
                  ? 'Release now to cast onto the Stack!'
                  : 'Empty — drag any spell upward from hand or right-click to cast'}
              </span>
            ) : (
              <div className="stack-items-scroll">
                {view.stack.map((item, idx) => {
                  const ctrl = view.players.find((p) => p.seat === item.controller);
                  const isTop = idx === 0;
                  const card = resolveCard(item, catalog);
                  const face = card ? activeFace(card, 0) : null;
                  const thumbUrl = faceImageUrl(face, 'small');
                  const isAbility = item.kind[0] === 'Placeholder';
                  const isTargeted =
                    item.kind[0] === 'Card' && targetedObjectIds.has(item.kind[1]);

                  return (
                    <div
                      key={item.id}
                      className={`stack-pill ${isTop ? 'top-of-stack' : ''} ${
                        isTargeted ? 'is-targeted' : ''
                      } ${isAbility ? 'is-ability' : ''}`}
                      data-arrow-anchor={`stack:${item.id}`}
                      onPointerEnter={(e) => {
                        if (tableStore.getDrag()) return;
                        if (card) {
                          tableStore.setHovered({ card, activeFace: 0, anchorX: e.clientX });
                        }
                      }}
                      onPointerLeave={() => tableStore.setHovered(null)}
                      onContextMenu={(e) => {
                        e.preventDefault();
                        onOpenContextMenu(e, { kind: 'stack_item', item });
                      }}
                    >
                      <span className="stack-rank-dot">
                        {isTop ? 'TOP' : `#${view.stack.length - idx}`}
                      </span>

                      {thumbUrl ? (
                        <img
                          className="stack-thumb"
                          src={thumbUrl}
                          alt={item.label}
                          crossOrigin="anonymous"
                          decoding="async"
                          draggable={false}
                        />
                      ) : (
                        <span className="stack-thumb-glyph">{isAbility ? '✦' : '❖'}</span>
                      )}

                      <div className="stack-pill-info">
                        <span className="stack-pill-name">{item.label}</span>
                        <span className="stack-pill-sub">
                          {ctrl?.name ?? `Seat ${item.controller + 1}`}
                          {item.targets.length > 0 && (
                            <span className="stack-target-badge">
                              {' '}
                              → {item.targets.map((t) => describeTarget(t, view, catalog)).join(', ')}
                            </span>
                          )}
                        </span>
                      </div>

                      {isTargeted && <span className="stack-targeted-tag">TARGETED</span>}

                      {canAct && (
                        <div className="stack-pill-controls">
                          {isTop && (
                            <button
                              className="stack-pill-btn resolve"
                              title="Resolve top of stack"
                              onClick={() => onCommand(cmd.resolveTopOfStack())}
                            >
                              Resolve
                            </button>
                          )}
                          <button
                            className="stack-pill-btn"
                            title="Draw target arrow from this stack item"
                            onClick={() => onStartArrow(['Stack_item', item.id], item.label)}
                          >
                            →
                          </button>
                          <button
                            className="stack-pill-btn counter"
                            title="Counter this stack item"
                            onClick={() => onCommand(cmd.counterStackItem(item.id))}
                          >
                            {isTop ? 'Counter' : '✕'}
                          </button>
                        </div>
                      )}
                    </div>
                  );
                })}
              </div>
            )}
          </div>

          <div className={`priority-dock ${isMyPriority ? 'my-priority' : ''}`}>
            <span className="priority-indicator">
              {isMyPriority && <span className="priority-dot" />}
              {priorityPlayer
                ? isMyPriority
                  ? 'YOUR PRIORITY'
                  : `Prio: ${priorityPlayer.name}`
                : 'No Priority'}
            </span>
            {canAct && (
              <div className="priority-actions">
                <button
                  className={`pass-btn ${isMyPriority ? 'pass-cta' : ''}`}
                  onClick={() => onCommand(cmd.passPriority())}
                  title="Shortcut: Space"
                >
                  Pass <span className="kbd-pill">Space</span>
                </button>
                <button
                  className="btn-hold"
                  onClick={() => onCommand(cmd.reopenPriority())}
                  title="Reopen the priority round if someone passed too fast (Shortcut: H)"
                >
                  Hold!
                </button>
              </div>
            )}
          </div>
        </div>
      </div>
    );
  },
);

TurnSkeletonBar.displayName = 'TurnSkeletonBar';
