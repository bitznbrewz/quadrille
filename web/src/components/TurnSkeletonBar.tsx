import React, { useEffect, useState } from 'react';
import {
  ALL_STEPS,
  ArrowSource,
  AutoPassMode,
  CardRef,
  Command,
  PlayerView,
  RulesAction,
  RulesStandingYield,
  RulesStateView,
  Seat,
  StepName,
  TableView,
  Target,
  activeFace,
  cmd,
  faceImageUrl,
  formatStandingYield,
  resolveCard,
} from '../protocol';
import { tableStore, useDragMeta } from '../store/tableStore';
import { ContextMenuTarget } from './ContextMenu';

interface TurnSkeletonBarProps {
  view: TableView;
  catalog: ReadonlyMap<number, CardRef>;
  mySeat: Seat | null;
  selfPlayer: PlayerView | null;
  variant?: 'desktop' | 'compact-wide-rail';
  rulesState?: RulesStateView | null;
  onRulesAction?: (action: RulesAction) => void;
  onSetStandingYield?: (y: RulesStandingYield | null) => void;
  onSetHoldPriority?: (hold: boolean) => void;
  legalTargetStackIds?: ReadonlySet<number>;
  selectedTargetStackId?: number | null;
  onPickTargetStackItem?: (stackId: number) => void;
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
  if (target[0] === 'Stack_item') {
    const sid = target[1];
    const st = view.stack.find((s) => s.id === sid);
    return st ? st.label : `Stack #${sid}`;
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
    variant = 'desktop',
    rulesState,
    onRulesAction,
    onSetStandingYield,
    onSetHoldPriority,
    legalTargetStackIds,
    selectedTargetStackId = null,
    onPickTargetStackItem,
    onCommand,
    onOpenStackModal,
    onOpenContextMenu,
    onStartArrow,
  }) => {
    const drag = useDragMeta();
    const [yieldMenuOpen, setYieldMenuOpen] = useState(false);

    useEffect(() => {
      if (!yieldMenuOpen) return;
      const closeOnOutside = (e: PointerEvent) => {
        if (
          e.target instanceof Element &&
          (e.target.closest('.compact-yield-popover') ||
            e.target.closest('.compact-yield-trigger'))
        ) {
          return;
        }
        setYieldMenuOpen(false);
      };
      const closeOnKey = (e: KeyboardEvent) => {
        if (e.key === 'Escape') setYieldMenuOpen(false);
      };
      window.addEventListener('pointerdown', closeOnOutside, true);
      window.addEventListener('keydown', closeOnKey);
      return () => {
        window.removeEventListener('pointerdown', closeOnOutside, true);
        window.removeEventListener('keydown', closeOnKey);
      };
    }, [yieldMenuOpen]);

    useEffect(() => {
      setYieldMenuOpen(false);
    }, [view.turn_number, view.step, rulesState?.awaiting_seat]);
    const canAct = mySeat !== null;
    const isRulesActive =
      rulesState?.mode[0] === 'Rules_enforced' && rulesState.phase[0] === 'Active';
    const isRulesEnforced = rulesState?.mode[0] === 'Rules_enforced';
    const activePlayer = view.players.find((p) => p.seat === view.active_player);
    const priorityPlayer =
      view.priority !== null ? view.players.find((p) => p.seat === view.priority) : null;
    const awaitingPlayer =
      rulesState && rulesState.awaiting_seat !== null
        ? view.players.find((p) => p.seat === rulesState.awaiting_seat) ?? null
        : null;
    const isMyPriority = isRulesActive
      ? mySeat !== null && rulesState?.pending_prompt?.[0] === 'Priority'
      : mySeat !== null && view.priority === mySeat;
    const isAwaitingMe =
      isRulesActive && mySeat !== null && rulesState?.awaiting_seat === mySeat;
    const priorityChoices =
      isRulesActive && rulesState?.pending_prompt?.[0] === 'Priority'
        ? rulesState.pending_prompt[1].choices
        : [];
    const nonPassPlayCount = priorityChoices.filter((c) => c.kind[0] !== 'Pass').length;

    const currentStep: StepName = view.step[0];
    const myAutoPass = selfPlayer?.auto_pass[0] ?? 'Off';
    const isStackDropActive = !isRulesActive && drag?.activeDropZone === 'stack';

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

    // Rules-mode targets distinguish stack IDs from permanent IDs. A prepared
    // spell can share a source ID with a permanent that is itself targeted.
    const targetedObjectIds = new Set<number>();
    const targetedStackIds = new Set<number>();
    for (const st of view.stack) {
      for (const t of st.targets) {
        if (t[0] === 'Object') targetedObjectIds.add(t[1]);
        else if (t[0] === 'Stack_item') targetedStackIds.add(t[1]);
      }
    }
    for (const arr of view.arrows) {
      if (arr.target[0] === 'Object') targetedObjectIds.add(arr.target[1]);
      else if (arr.target[0] === 'Stack_item') targetedStackIds.add(arr.target[1]);
    }

    const rulesPromptTitle = (() => {
      if (!isRulesActive || !rulesState) return null;
      if (rulesState.pending_prompt?.[0] === 'Priority') {
        if (nonPassPlayCount > 0) {
          return `YOUR PRIORITY · ${nonPassPlayCount} ${nonPassPlayCount === 1 ? 'play' : 'plays'}`;
        }
        return 'FULL CONTROL · Pass only';
      }
      if (rulesState.pending_prompt?.[0] === 'Declare_attackers') return 'DECLARE ATTACKERS';
      if (rulesState.pending_prompt?.[0] === 'Declare_blockers') return 'DECLARE BLOCKERS';
      if (rulesState.pending_prompt?.[0] === 'Choose_options') return 'DECISION REQUIRED';
      if (awaitingPlayer) return `Waiting: ${awaitingPlayer.name}`;
      return 'Resolving…';
    })();

    if (variant === 'compact-wide-rail') {
      const passLabel = view.stack.length > 0 ? 'Resolve' : 'Pass';
      const showStackSection = view.stack.length > 0 || (!isRulesActive && isStackDropActive);
      return (
        <aside className="compact-right-rail">
          <div className="compact-rail-turn" title={`Turn ${view.turn_number} · ${activePlayer?.name ?? '—'}`}>
            <span className="turn-num">T{view.turn_number}</span>
            <span className="compact-rail-active-name">{activePlayer?.name ?? '—'}</span>
          </div>

          <div
            className={`compact-rail-steps ${isRulesEnforced ? 'is-rules-locked' : ''}`}
            title={
              isRulesEnforced
                ? 'Steps advance automatically under CR rules'
                : 'Tap any step to jump manually'
            }
          >
            {ALL_STEPS.map((st) => (
              <button
                key={st.key}
                type="button"
                className={`compact-rail-step ${currentStep === st.key ? 'active' : ''}`}
                disabled={!canAct || isRulesEnforced}
                title={st.label}
                onClick={() => {
                  if (!isRulesEnforced) onCommand(cmd.setStep([st.key]));
                }}
              >
                {currentStep === st.key && <span className="step-dot" />}
                <span>{st.short}</span>
              </button>
            ))}
          </div>

          {showStackSection && (
            <div
              className={`compact-rail-stack ${isStackDropActive ? 'drop-target-active' : ''}`}
              data-drop-zone={isRulesActive ? undefined : 'stack'}
            >
              <div className="compact-rail-stack-head">
                <span>STACK</span>
                <span className="stack-head-count">{view.stack.length}</span>
              </div>
              <div className="compact-rail-stack-list">
                {view.stack.map((item, idx) => {
                  const ctrl = view.players.find((p) => p.seat === item.controller);
                  const isTop = idx === 0;
                  const card = resolveCard(item, catalog);
                  const isAbility = item.kind[0] === 'Placeholder';
                  const isTargeted =
                    targetedStackIds.has(item.id) ||
                    (!isRulesEnforced && item.kind[0] === 'Card' && targetedObjectIds.has(item.kind[1]));
                  const isLegalTargetStack = Boolean(legalTargetStackIds?.has(item.id));
                  const isSelectedTargetStack = selectedTargetStackId === item.id;
                  return (
                    <div
                      key={item.id}
                      className={`compact-rail-stack-item ${isTop ? 'top-of-stack' : ''} ${
                        isAbility ? 'is-ability' : ''
                      } ${isTargeted ? 'is-targeted' : ''} ${
                        isLegalTargetStack ? 'is-legal-target' : ''
                      } ${isSelectedTargetStack ? 'is-selected-target' : ''}`}
                      data-arrow-anchor={`stack:${item.id}`}
                      onClick={() => {
                        if (isLegalTargetStack) {
                          onPickTargetStackItem?.(item.id);
                        }
                      }}
                      onPointerEnter={(e) => {
                        if (e.pointerType === 'touch' || tableStore.getDrag()) return;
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
                      <div className="compact-rail-stack-top">
                        <span className="stack-rank-dot">
                          {isTop ? 'TOP' : `#${view.stack.length - idx}`}
                        </span>
                        <span className="compact-rail-stack-name" title={item.label}>
                          {item.label}
                        </span>
                      </div>
                      <div className="compact-rail-stack-sub">
                        {ctrl?.name ?? `S${item.controller + 1}`}
                        {item.targets.length > 0 && (
                          <span className="stack-target-badge">
                            {' '}
                            → {item.targets.map((t) => describeTarget(t, view, catalog)).join(', ')}
                          </span>
                        )}
                      </div>
                      {isSelectedTargetStack && (
                        <span className="stack-target-pick-tag is-picked">✓ TGT</span>
                      )}
                      {!isSelectedTargetStack && isLegalTargetStack && (
                        <span className="stack-target-pick-tag">TARGET</span>
                      )}
                      {canAct && !isRulesEnforced && (
                        <div className="compact-rail-stack-btns">
                          {isTop && (
                            <button
                              type="button"
                              className="stack-pill-btn resolve"
                              onClick={(e) => {
                                e.stopPropagation();
                                onCommand(cmd.resolveTopOfStack());
                              }}
                            >
                              Res
                            </button>
                          )}
                          <button
                            type="button"
                            className="stack-pill-btn counter"
                            onClick={(e) => {
                              e.stopPropagation();
                              onCommand(cmd.counterStackItem(item.id));
                            }}
                          >
                            ✕
                          </button>
                        </div>
                      )}
                    </div>
                  );
                })}
              </div>
            </div>
          )}

          <div className={`compact-rail-priority ${isAwaitingMe || isMyPriority ? 'my-priority' : ''}`}>
            {isRulesActive && rulesState ? (
              <>
                <div className="compact-rail-status">
                  {isAwaitingMe && <span className="priority-dot" />}
                  <span className="compact-rail-status-text">
                    {rulesState.pending_prompt?.[0] === 'Priority'
                      ? nonPassPlayCount > 0
                        ? `${nonPassPlayCount} ${nonPassPlayCount === 1 ? 'play' : 'plays'}`
                        : 'Pass only'
                      : rulesState.pending_prompt?.[0] === 'Declare_attackers'
                        ? 'Attackers'
                        : rulesState.pending_prompt?.[0] === 'Declare_blockers'
                          ? 'Blockers'
                          : rulesState.pending_prompt?.[0] === 'Choose_options'
                            ? 'Decide'
                            : awaitingPlayer
                              ? `${awaitingPlayer.name}…`
                              : 'Resolving…'}
                  </span>
                </div>

                {canAct && rulesState.pending_prompt?.[0] === 'Priority' ? (
                  <div className="compact-rail-btn-stack">
                    <button
                      type="button"
                      className="pass-btn pass-cta compact-rail-pass-btn"
                      onClick={() => onRulesAction?.(['Pass', { standing_yield: null }])}
                    >
                      {passLabel}
                    </button>
                    <button
                      type="button"
                      className={`compact-yield-trigger compact-rail-yield-btn ${yieldMenuOpen ? 'is-open' : ''}`}
                      onClick={() => setYieldMenuOpen((v) => !v)}
                    >
                      Yield ⌄
                    </button>
                  </div>
                ) : canAct && rulesState.my_standing_yield ? (
                  <button
                    type="button"
                    className="btn-hold compact-rail-yield-btn"
                    onClick={() => onSetStandingYield?.(null)}
                  >
                    Cancel Yield ✕
                  </button>
                ) : canAct ? (
                  <button
                    type="button"
                    className={`compact-rail-hold-btn ${
                      rulesState.my_hold_priority ? 'is-full-control' : ''
                    }`}
                    onClick={() => onSetHoldPriority?.(!rulesState.my_hold_priority)}
                  >
                    {rulesState.my_hold_priority ? 'Full Ctrl' : 'Smart AP'}
                  </button>
                ) : null}

                {yieldMenuOpen && (
                  <div className="compact-yield-popover is-rail-popover">
                    <button
                      type="button"
                      onClick={() => {
                        setYieldMenuOpen(false);
                        onRulesAction?.(['Pass', { standing_yield: ['Until_my_turn'] }]);
                      }}
                    >
                      Yield: My Turn
                    </button>
                    <button
                      type="button"
                      onClick={() => {
                        setYieldMenuOpen(false);
                        onRulesAction?.(['Pass', { standing_yield: ['Until_combat'] }]);
                      }}
                    >
                      Yield: Combat
                    </button>
                    <button
                      type="button"
                      className="smart"
                      onClick={() => {
                        setYieldMenuOpen(false);
                        onRulesAction?.(['Pass', { standing_yield: ['Wake_on_high_leverage'] }]);
                      }}
                    >
                      Smart Yield
                    </button>
                    <div className="compact-popover-divider" />
                    <button
                      type="button"
                      onClick={() => {
                        onSetHoldPriority?.(!rulesState.my_hold_priority);
                        setYieldMenuOpen(false);
                      }}
                    >
                      {rulesState.my_hold_priority ? '✓ Hold Priority (ON)' : 'Hold Priority (Off)'}
                    </button>
                  </div>
                )}
              </>
            ) : (
              <>
                <div className="compact-rail-status">
                  {isMyPriority && <span className="priority-dot" />}
                  <span className="compact-rail-status-text">
                    {priorityPlayer
                      ? isMyPriority
                        ? 'Your Prio'
                        : priorityPlayer.name
                      : 'No Prio'}
                  </span>
                </div>
                {canAct && !isRulesEnforced && (
                  <div className="compact-rail-btn-stack">
                    <button
                      type="button"
                      className={`pass-btn compact-rail-pass-btn ${isMyPriority ? 'pass-cta' : ''}`}
                      onClick={() => onCommand(cmd.passPriority())}
                    >
                      {passLabel}
                    </button>
                    <button
                      type="button"
                      className={`compact-yield-trigger compact-rail-yield-btn ${yieldMenuOpen ? 'is-open' : ''}`}
                      onClick={() => setYieldMenuOpen((v) => !v)}
                    >
                      Turn ⌄
                    </button>
                  </div>
                )}
                {yieldMenuOpen && canAct && !isRulesEnforced && (
                  <div className="compact-yield-popover is-rail-popover">
                    <button
                      type="button"
                      onClick={() => {
                        setYieldMenuOpen(false);
                        onCommand(cmd.nextStep());
                      }}
                    >
                      Next Step
                    </button>
                    <button
                      type="button"
                      onClick={() => {
                        setYieldMenuOpen(false);
                        onCommand(cmd.endTurn());
                      }}
                    >
                      End Turn
                    </button>
                    <button
                      type="button"
                      className="warn"
                      onClick={() => {
                        setYieldMenuOpen(false);
                        onCommand(cmd.reopenPriority());
                      }}
                    >
                      Hold Priority!
                    </button>
                    <button
                      type="button"
                      onClick={() => {
                        setYieldMenuOpen(false);
                        onOpenStackModal();
                      }}
                    >
                      + Trigger
                    </button>
                  </div>
                )}
              </>
            )}
          </div>
        </aside>
      );
    }

    return (
      <div className="arena-mid-ribbon">
        <div className="center-bar">
          <div className="turn-emblem">
            <span className="turn-num">T{view.turn_number}</span>
            <span className="turn-sep">·</span>
            <span className="turn-active-name">{activePlayer?.name ?? '—'}</span>
          </div>

          <div
            className={`step-strip ${isRulesEnforced ? 'is-rules-locked' : ''}`}
            title={
              isRulesEnforced
                ? 'Steps advance automatically under CR rules'
                : 'Click any step to jump manually'
            }
          >
            {ALL_STEPS.map((st) => (
              <button
                key={st.key}
                className={`step-chip ${currentStep === st.key ? 'active' : ''}`}
                disabled={!canAct || isRulesEnforced}
                title={st.label}
                onClick={() => {
                  if (!isRulesEnforced) onCommand(cmd.setStep([st.key]));
                }}
              >
                {currentStep === st.key && <span className="step-dot" />}
                {st.short}
              </button>
            ))}
          </div>

          {canAct && !isRulesEnforced && (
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

          {canAct && isRulesActive && rulesState && (
            <div className="topbar-group rules-autopass-bar">
              {rulesState.auto_passes_compressed > 0 && (
                <span
                  className="rules-compressed-pill"
                  title={`${rulesState.auto_passes_compressed} empty priority windows automatically compressed`}
                >
                  ⚡ {rulesState.auto_passes_compressed} auto-passed
                </span>
              )}

              {rulesState.my_standing_yield && (
                <span className="rules-yield-active-pill">
                  <span>Yielding: {formatStandingYield(rulesState.my_standing_yield)}</span>
                  <button
                    type="button"
                    className="rules-yield-cancel-btn"
                    onClick={() => onSetStandingYield?.(null)}
                    title="Cancel standing yield"
                  >
                    Cancel ✕
                  </button>
                </span>
              )}

              <button
                type="button"
                className={`rules-hold-toggle ${rulesState.my_hold_priority ? 'is-full-control' : 'is-smart'}`}
                onClick={() => onSetHoldPriority?.(!rulesState.my_hold_priority)}
                title="Smart Auto-Pass automatically passes when you have no legal plays (tapped out / no instants). Turn on Full Control to stop at every priority window."
              >
                {rulesState.my_hold_priority ? 'Full Control: ON' : 'Auto-Pass: Smart'}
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
            data-drop-zone={isRulesActive ? undefined : 'stack'}
          >
            <div className="stack-head-badge">
              <span className="stack-head-title">STACK</span>
              <span className="stack-head-count">{view.stack.length}</span>
            </div>

            {canAct && !isRulesEnforced && (
              <button className="stack-pill-btn" onClick={onOpenStackModal}>
                + Trigger
              </button>
            )}

            {view.stack.length === 0 ? (
              <span className="stack-empty-msg">
                {isRulesEnforced
                  ? 'Stack is empty — spells and abilities resolve LIFO'
                  : isStackDropActive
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
                    targetedStackIds.has(item.id) ||
                    (!isRulesEnforced && item.kind[0] === 'Card' && targetedObjectIds.has(item.kind[1]));
                  const isLegalTargetStack = Boolean(legalTargetStackIds?.has(item.id));
                  const isSelectedTargetStack = selectedTargetStackId === item.id;

                  return (
                    <div
                      key={item.id}
                      className={`stack-pill ${isTop ? 'top-of-stack' : ''} ${
                        isTargeted ? 'is-targeted' : ''
                      } ${isAbility ? 'is-ability' : ''} ${
                        isLegalTargetStack ? 'is-legal-target' : ''
                      } ${isSelectedTargetStack ? 'is-selected-target' : ''}`}
                      data-arrow-anchor={`stack:${item.id}`}
                      onClick={() => {
                        if (isLegalTargetStack) {
                          onPickTargetStackItem?.(item.id);
                        }
                      }}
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
                        <span className="stack-pill-name" title={item.label}>{item.label}</span>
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

                      {isSelectedTargetStack && (
                        <span className="stack-target-pick-tag is-picked">✓ TARGET</span>
                      )}
                      {!isSelectedTargetStack && isLegalTargetStack && (
                        <span className="stack-target-pick-tag">TARGET</span>
                      )}
                      {isTargeted && !isLegalTargetStack && (
                        <span className="stack-targeted-tag">TARGETED</span>
                      )}

                      {canAct && !isRulesEnforced && (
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

          {isRulesActive && rulesState ? (
            <div className={`priority-dock rules-priority-dock ${isAwaitingMe ? 'my-priority' : ''}`}>
              <span className="priority-indicator">
                {isAwaitingMe && <span className="priority-dot" />}
                {rulesPromptTitle}
              </span>
              {canAct && rulesState.pending_prompt?.[0] === 'Priority' && (
                <div className="rules-priority-controls">
                  <button
                    type="button"
                    className="pass-btn pass-cta"
                    onClick={() => onRulesAction?.(['Pass', { standing_yield: null }])}
                    title="Pass priority once (Shortcut: Space)"
                  >
                    Pass <span className="kbd-pill">Space</span>
                  </button>
                  <div className="rules-yield-row">
                    <button
                      type="button"
                      className="rules-yield-btn"
                      onClick={() =>
                        onRulesAction?.(['Pass', { standing_yield: ['Until_my_turn'] }])
                      }
                      title="Pass and auto-yield until your next turn"
                    >
                      Yield: My Turn
                    </button>
                    <button
                      type="button"
                      className="rules-yield-btn"
                      onClick={() =>
                        onRulesAction?.(['Pass', { standing_yield: ['Until_combat'] }])
                      }
                      title="Pass and auto-yield until combat"
                    >
                      Yield: Combat
                    </button>
                    <button
                      type="button"
                      className="rules-yield-btn smart"
                      onClick={() =>
                        onRulesAction?.(['Pass', { standing_yield: ['Wake_on_high_leverage'] }])
                      }
                      title="Auto-yield unless a high-leverage threat or stack spell requires your attention"
                    >
                      Smart Yield
                    </button>
                  </div>
                </div>
              )}
              {canAct &&
                rulesState.pending_prompt?.[0] !== 'Priority' &&
                rulesState.my_standing_yield && (
                  <div className="priority-actions">
                    <button
                      type="button"
                      className="btn-hold"
                      onClick={() => onSetStandingYield?.(null)}
                    >
                      Cancel Yield ({formatStandingYield(rulesState.my_standing_yield)})
                    </button>
                  </div>
                )}
            </div>
          ) : (
            <div className={`priority-dock ${isMyPriority ? 'my-priority' : ''}`}>
              <span className="priority-indicator">
                {isMyPriority && <span className="priority-dot" />}
                {priorityPlayer
                  ? isMyPriority
                    ? 'YOUR PRIORITY'
                    : `Prio: ${priorityPlayer.name}`
                  : 'No Priority'}
              </span>
              {canAct && !isRulesEnforced && (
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
          )}
        </div>
      </div>
    );
  },
);

TurnSkeletonBar.displayName = 'TurnSkeletonBar';

/* ==================== COMPACT PORTRAIT OVERLAY CONTROLS ==================== */

export const CompactPhasePopover: React.FC<{
  view: TableView;
  mySeat: Seat | null;
  rulesState?: RulesStateView | null;
  onSetStandingYield?: (y: RulesStandingYield | null) => void;
  onSetHoldPriority?: (hold: boolean) => void;
  onCommand: (c: Command) => number;
  onClose: () => void;
}> = ({
  view,
  mySeat,
  rulesState,
  onSetStandingYield,
  onSetHoldPriority,
  onCommand,
  onClose,
}) => {
  const canAct = mySeat !== null;
  const isRulesEnforced = rulesState?.mode[0] === 'Rules_enforced';
  const isRulesActive = isRulesEnforced && rulesState?.phase[0] === 'Active';
  const currentStep: StepName = view.step[0];
  const activePlayer = view.players.find((p) => p.seat === view.active_player);

  return (
    <div className="compact-phase-popover" onClick={(e) => e.stopPropagation()}>
      <div className="compact-popover-head">
        <span className="compact-popover-title">
          Turn {view.turn_number} · {activePlayer?.name ?? '—'}
        </span>
        <button type="button" className="compact-popover-close" onClick={onClose}>
          ✕
        </button>
      </div>
      <div className="compact-phase-grid">
        {ALL_STEPS.map((st) => (
          <button
            key={st.key}
            type="button"
            className={`step-chip ${currentStep === st.key ? 'active' : ''}`}
            disabled={!canAct || isRulesEnforced}
            title={st.label}
            onClick={() => {
              if (!isRulesEnforced) {
                onCommand(cmd.setStep([st.key]));
                onClose();
              }
            }}
          >
            {currentStep === st.key && <span className="step-dot" />}
            <span>{st.label}</span>
          </button>
        ))}
      </div>

      {canAct && isRulesActive && rulesState && (
        <div className="compact-phase-footer">
          <button
            type="button"
            className={`rules-hold-toggle ${rulesState.my_hold_priority ? 'is-full-control' : 'is-smart'}`}
            onClick={() => onSetHoldPriority?.(!rulesState.my_hold_priority)}
          >
            {rulesState.my_hold_priority ? 'Full Control: ON' : 'Auto-Pass: Smart'}
          </button>
          {rulesState.my_standing_yield && (
            <button
              type="button"
              className="rules-yield-cancel-btn"
              onClick={() => onSetStandingYield?.(null)}
            >
              Cancel Yield ({formatStandingYield(rulesState.my_standing_yield)}) ✕
            </button>
          )}
        </div>
      )}

      {canAct && !isRulesEnforced && (
        <div className="compact-phase-footer">
          <button
            type="button"
            onClick={() => {
              onCommand(cmd.nextStep());
              onClose();
            }}
          >
            Next Step
          </button>
          <button
            type="button"
            onClick={() => {
              onCommand(cmd.endTurn());
              onClose();
            }}
          >
            End Turn
          </button>
        </div>
      )}
    </div>
  );
};

export const CompactStackSheet: React.FC<{
  view: TableView;
  catalog: ReadonlyMap<number, CardRef>;
  mySeat: Seat | null;
  rulesState?: RulesStateView | null;
  legalTargetStackIds?: ReadonlySet<number>;
  selectedTargetStackId?: number | null;
  onPickTargetStackItem?: (stackId: number) => void;
  onCommand: (c: Command) => number;
  onOpenStackModal: () => void;
  onOpenContextMenu: (e: React.MouseEvent, target: ContextMenuTarget) => void;
  onStartArrow: (source: ArrowSource, label: string) => void;
  onClose: () => void;
}> = ({
  view,
  catalog,
  mySeat,
  rulesState,
  legalTargetStackIds,
  selectedTargetStackId = null,
  onPickTargetStackItem,
  onCommand,
  onOpenStackModal,
  onOpenContextMenu,
  onStartArrow,
  onClose,
}) => {
  const canAct = mySeat !== null;
  const isRulesEnforced = rulesState?.mode[0] === 'Rules_enforced';

  return (
    <div className="compact-stack-sheet" onClick={(e) => e.stopPropagation()}>
      <div className="compact-popover-head">
        <span className="compact-popover-title">STACK ({view.stack.length}) · LIFO</span>
        <div className="compact-popover-head-actions">
          {canAct && !isRulesEnforced && (
            <button
              type="button"
              className="stack-pill-btn"
              onClick={() => {
                onClose();
                onOpenStackModal();
              }}
            >
              + Trigger
            </button>
          )}
          <button type="button" className="compact-popover-close" onClick={onClose}>
            ✕
          </button>
        </div>
      </div>

      {view.stack.length === 0 ? (
        <div className="compact-stack-empty">Stack is empty.</div>
      ) : (
        <div className="compact-stack-sheet-list">
          {view.stack.map((item, idx) => {
            const ctrl = view.players.find((p) => p.seat === item.controller);
            const isTop = idx === 0;
            const card = resolveCard(item, catalog);
            const face = card ? activeFace(card, 0) : null;
            const thumbUrl = faceImageUrl(face, 'small');
            const isAbility = item.kind[0] === 'Placeholder';
            const isLegalTargetStack = Boolean(legalTargetStackIds?.has(item.id));
            const isSelectedTargetStack = selectedTargetStackId === item.id;

            return (
              <div
                key={item.id}
                className={`stack-pill ${isTop ? 'top-of-stack' : ''} ${
                  isAbility ? 'is-ability' : ''
                } ${isLegalTargetStack ? 'is-legal-target' : ''} ${
                  isSelectedTargetStack ? 'is-selected-target' : ''
                }`}
                data-arrow-anchor={`stack:${item.id}`}
                onClick={() => {
                  if (isLegalTargetStack) {
                    onPickTargetStackItem?.(item.id);
                    onClose();
                  }
                }}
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
                  <span className="stack-pill-name" title={item.label}>{item.label}</span>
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
                {isSelectedTargetStack && (
                  <span className="stack-target-pick-tag is-picked">✓ TGT</span>
                )}
                {!isSelectedTargetStack && isLegalTargetStack && (
                  <span className="stack-target-pick-tag">TARGET</span>
                )}
                {canAct && !isRulesEnforced && (
                  <div className="stack-pill-controls">
                    {isTop && (
                      <button
                        type="button"
                        className="stack-pill-btn resolve"
                        onClick={() => onCommand(cmd.resolveTopOfStack())}
                      >
                        Resolve
                      </button>
                    )}
                    <button
                      type="button"
                      className="stack-pill-btn"
                      onClick={() => {
                        onStartArrow(['Stack_item', item.id], item.label);
                        onClose();
                      }}
                    >
                      →
                    </button>
                    <button
                      type="button"
                      className="stack-pill-btn counter"
                      onClick={() => onCommand(cmd.counterStackItem(item.id))}
                    >
                      ✕
                    </button>
                  </div>
                )}
              </div>
            );
          })}
        </div>
      )}
    </div>
  );
};

export const CompactFloatingPriority: React.FC<{
  view: TableView;
  mySeat: Seat | null;
  rulesState?: RulesStateView | null;
  onRulesAction?: (action: RulesAction) => void;
  onSetStandingYield?: (y: RulesStandingYield | null) => void;
  onSetHoldPriority?: (hold: boolean) => void;
  onCommand: (c: Command) => number;
}> = ({
  view,
  mySeat,
  rulesState,
  onRulesAction,
  onSetStandingYield,
  onSetHoldPriority,
  onCommand,
}) => {
  const [menuOpen, setMenuOpen] = useState(false);

  useEffect(() => {
    if (!menuOpen) return;
    const closeOnOutside = (e: PointerEvent) => {
      if (
        e.target instanceof Element &&
        (e.target.closest('.compact-yield-popover') ||
          e.target.closest('.compact-float-chevron'))
      ) {
        return;
      }
      setMenuOpen(false);
    };
    const closeOnKey = (e: KeyboardEvent) => {
      if (e.key === 'Escape') setMenuOpen(false);
    };
    window.addEventListener('pointerdown', closeOnOutside, true);
    window.addEventListener('keydown', closeOnKey);
    return () => {
      window.removeEventListener('pointerdown', closeOnOutside, true);
      window.removeEventListener('keydown', closeOnKey);
    };
  }, [menuOpen]);

  useEffect(() => {
    setMenuOpen(false);
  }, [view.turn_number, view.step, rulesState?.awaiting_seat]);

  const canAct = mySeat !== null;
  const isRulesEnforced = rulesState?.mode[0] === 'Rules_enforced';
  const isRulesActive = isRulesEnforced && rulesState?.phase[0] === 'Active';
  const priorityPlayer =
    view.priority !== null ? view.players.find((p) => p.seat === view.priority) : null;
  const awaitingPlayer =
    rulesState && rulesState.awaiting_seat !== null
      ? view.players.find((p) => p.seat === rulesState.awaiting_seat) ?? null
      : null;

  const isMyPriority = isRulesActive
    ? mySeat !== null && rulesState?.pending_prompt?.[0] === 'Priority'
    : mySeat !== null && view.priority === mySeat;

  const passLabel = view.stack.length > 0 ? 'Resolve' : 'Pass';

  if (isRulesActive && rulesState) {
    if (canAct && rulesState.pending_prompt?.[0] === 'Priority') {
      return (
        <div className="compact-float-priority is-active">
          {menuOpen && (
            <div className="compact-yield-popover is-float-popover">
              <button
                type="button"
                onClick={() => {
                  setMenuOpen(false);
                  onRulesAction?.(['Pass', { standing_yield: ['Until_my_turn'] }]);
                }}
              >
                Yield: My Turn
              </button>
              <button
                type="button"
                onClick={() => {
                  setMenuOpen(false);
                  onRulesAction?.(['Pass', { standing_yield: ['Until_combat'] }]);
                }}
              >
                Yield: Combat
              </button>
              <button
                type="button"
                className="smart"
                onClick={() => {
                  setMenuOpen(false);
                  onRulesAction?.(['Pass', { standing_yield: ['Wake_on_high_leverage'] }]);
                }}
              >
                Smart Yield
              </button>
              <div className="compact-popover-divider" />
              <button
                type="button"
                onClick={() => {
                  onSetHoldPriority?.(!rulesState.my_hold_priority);
                  setMenuOpen(false);
                }}
              >
                {rulesState.my_hold_priority ? '✓ Hold Priority (ON)' : 'Hold Priority (Off)'}
              </button>
            </div>
          )}
          <div className="compact-float-split">
            <button
              type="button"
              className="compact-float-pass-btn pass-cta"
              onClick={() => onRulesAction?.(['Pass', { standing_yield: null }])}
            >
              {passLabel}
            </button>
            <button
              type="button"
              className={`compact-float-chevron ${menuOpen ? 'is-open' : ''}`}
              onClick={() => setMenuOpen((v) => !v)}
              aria-label="Yield options"
              title="Yield & Hold Priority options"
            >
              ⌄
            </button>
          </div>
        </div>
      );
    }

    if (canAct && rulesState.my_standing_yield) {
      return (
        <div className="compact-float-priority is-yielding">
          <button
            type="button"
            className="compact-float-cancel-yield"
            onClick={() => onSetStandingYield?.(null)}
          >
            Cancel Yield ✕
          </button>
        </div>
      );
    }

    const waitText =
      rulesState.pending_prompt?.[0] === 'Declare_attackers'
        ? 'Declare Attackers'
        : rulesState.pending_prompt?.[0] === 'Declare_blockers'
          ? 'Declare Blockers'
          : rulesState.pending_prompt?.[0] === 'Choose_options'
            ? 'Decision…'
            : awaitingPlayer
              ? `${awaitingPlayer.name} thinking…`
              : 'Resolving…';

    return (
      <div className="compact-float-priority is-waiting" aria-live="polite">
        <span className="compact-float-wait-pill">{waitText}</span>
      </div>
    );
  }

  // Manual Sandbox floating priority control
  if (!canAct || isRulesEnforced) {
    return null;
  }

  return (
    <div className={`compact-float-priority ${isMyPriority ? 'is-active' : 'is-manual-idle'}`}>
      {menuOpen && (
        <div className="compact-yield-popover is-float-popover">
          <button
            type="button"
            onClick={() => {
              setMenuOpen(false);
              onCommand(cmd.nextStep());
            }}
          >
            Next Step
          </button>
          <button
            type="button"
            onClick={() => {
              setMenuOpen(false);
              onCommand(cmd.endTurn());
            }}
          >
            End Turn
          </button>
          <button
            type="button"
            className="warn"
            onClick={() => {
              setMenuOpen(false);
              onCommand(cmd.reopenPriority());
            }}
          >
            Hold!
          </button>
        </div>
      )}
      <div className="compact-float-split">
        <button
          type="button"
          className={`compact-float-pass-btn ${isMyPriority ? 'pass-cta' : 'is-idle'}`}
          onClick={() => onCommand(cmd.passPriority())}
          title={priorityPlayer ? `Priority: ${priorityPlayer.name}` : 'Pass priority'}
        >
          {isMyPriority ? (
            passLabel
          ) : priorityPlayer ? (
            <>
              <span className="compact-float-prio-tag">PRIO</span>
              <span className="compact-float-prio-name">{priorityPlayer.name}</span>
            </>
          ) : (
            'Pass'
          )}
        </button>
        <button
          type="button"
          className={`compact-float-chevron ${menuOpen ? 'is-open' : ''}`}
          onClick={() => setMenuOpen((v) => !v)}
          aria-label="Turn actions"
        >
          ⌄
        </button>
      </div>
    </div>
  );
};
