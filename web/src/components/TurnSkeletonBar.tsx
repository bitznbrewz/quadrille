import React, { useState } from 'react';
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
  VisibleObject,
  cmd,
} from '../protocol';
import { ContextMenuTarget } from './ContextMenu';

interface TurnSkeletonBarProps {
  view: TableView;
  mySeat: Seat | null;
  selfPlayer: PlayerView | null;
  onCommand: (c: Command) => void;
  onOpenStackModal: () => void;
  onOpenContextMenu: (e: React.MouseEvent, target: ContextMenuTarget) => void;
  onStartArrow: (source: ArrowSource, label: string) => void;
  onHover: (item: { card: CardRef; activeFace: number; obj?: VisibleObject } | null) => void;
}

export const TurnSkeletonBar: React.FC<TurnSkeletonBarProps> = ({
  view,
  mySeat,
  selfPlayer,
  onCommand,
  onOpenStackModal,
  onOpenContextMenu,
  onStartArrow,
  onHover,
}) => {
  const [stackDropHover, setStackDropHover] = useState(false);

  const canAct = mySeat !== null;
  const activePlayer = view.players.find((p) => p.seat === view.active_player);
  const priorityPlayer =
    view.priority !== null ? view.players.find((p) => p.seat === view.priority) : null;
  const isMyPriority = mySeat !== null && view.priority === mySeat;
  const currentStep: StepName = view.step[0];
  const myAutoPass = selfPlayer?.auto_pass[0] ?? 'Off';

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

  return (
    <>
      <div className="center-bar">
        <div style={{ fontWeight: 700, color: '#fcd34d', whiteSpace: 'nowrap' }}>
          Turn {view.turn_number} · {activePlayer?.name ?? '—'}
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
              {st.short}
            </button>
          ))}
        </div>

        <div className={`priority-banner ${isMyPriority ? 'my-priority' : ''}`}>
          <span>
            {priorityPlayer
              ? isMyPriority
                ? 'YOUR PRIORITY'
                : `Priority: ${priorityPlayer.name}`
              : 'No Priority'}
          </span>
          {canAct && (
            <button
              className={isMyPriority ? 'primary' : ''}
              onClick={() => onCommand(cmd.passPriority())}
              title="Shortcut: Space"
            >
              Pass (Space)
            </button>
          )}
          {canAct && (
            <button
              className="warn"
              onClick={() => onCommand(cmd.reopenPriority())}
              title="Reopen the priority round if someone passed too fast (Shortcut: H)"
            >
              Hold on!
            </button>
          )}
        </div>

        {canAct && (
          <div className="topbar-group">
            <select
              value={myAutoPass}
              onChange={(e) => handleAutoPassChange(e.target.value)}
              style={{
                background: '#0d121a',
                border: '1px solid #465a78',
                borderRadius: 6,
                padding: '4px 8px',
                fontSize: 12,
              }}
              title="Auto-pass priority setting (automatically stops if an opponent adds to the stack)"
            >
              <option value="Off">Auto-pass: Off</option>
              <option value="Until_stack_changes">Auto-pass: Until stack changes</option>
              <option value="Until_end_of_turn">Auto-pass: Until end of turn</option>
              <option value="Until_my_next_turn">Auto-pass: Until my next turn</option>
            </select>
            <button onClick={() => onCommand(cmd.nextStep())} title="Shortcut: N">
              Next Step
            </button>
            <button onClick={() => onCommand(cmd.endTurn())} title="Shortcut: E">
              End Turn
            </button>
          </div>
        )}
      </div>

      <div
        className={`stack-strip ${stackDropHover ? 'drop-target-active' : ''}`}
        onDragOver={(e) => {
          if (!canAct) return;
          e.preventDefault();
          setStackDropHover(true);
        }}
        onDragLeave={() => setStackDropHover(false)}
        onDrop={(e) => {
          e.preventDefault();
          setStackDropHover(false);
          if (!canAct) return;
          const rawId = e.dataTransfer.getData('application/x-quadrille-object-id');
          if (!rawId) return;
          const oid = parseInt(rawId, 10);
          if (!Number.isNaN(oid)) onCommand(cmd.cast(oid));
        }}
      >
        <strong style={{ color: '#c4b5fd', fontSize: 12, whiteSpace: 'nowrap' }}>
          STACK ({view.stack.length})
        </strong>

        {canAct && (
          <button className="stack-pill-btn" onClick={onOpenStackModal}>
            + Trigger / Ability
          </button>
        )}

        {view.stack.length > 0 && canAct && (
          <button
            className="stack-pill-btn primary"
            onClick={() => onCommand(cmd.resolveTopOfStack())}
          >
            Resolve Top
          </button>
        )}

        {view.stack.length === 0 ? (
          <span style={{ color: '#93a1b8', fontSize: 12 }}>
            Empty — drag a card here (or double-click in hand) to cast, or add an ability/trigger placeholder.
          </span>
        ) : (
          view.stack.map((item, idx) => {
            const ctrl = view.players.find((p) => p.seat === item.controller);
            const isTop = idx === 0;
            return (
              <div
                key={item.id}
                className={`stack-pill ${isTop ? 'top-of-stack' : ''}`}
                data-arrow-anchor={`stack:${item.id}`}
                onMouseEnter={() => {
                  if (item.card) onHover({ card: item.card, activeFace: 0 });
                }}
                onMouseLeave={() => onHover(null)}
                onContextMenu={(e) => {
                  e.preventDefault();
                  onOpenContextMenu(e, { kind: 'stack_item', item });
                }}
              >
                <span style={{ fontSize: 10, color: isTop ? '#fcd34d' : '#93a1b8', fontWeight: 700 }}>
                  {isTop ? 'TOP' : `#${view.stack.length - idx}`}
                </span>
                <span style={{ fontWeight: 600 }}>{item.label}</span>
                <span style={{ fontSize: 11, color: '#93a1b8' }}>({ctrl?.name ?? 'Seat'})</span>
                {canAct && (
                  <>
                    <button
                      className="stack-pill-btn"
                      title="Draw target arrow from this stack item"
                      onClick={() => onStartArrow(['Stack_item', item.id], item.label)}
                    >
                      →
                    </button>
                    <button
                      className="stack-pill-btn danger"
                      title="Counter this stack item"
                      onClick={() => onCommand(cmd.counterStackItem(item.id))}
                    >
                      ✕
                    </button>
                  </>
                )}
              </div>
            );
          })
        )}
      </div>
    </>
  );
};
