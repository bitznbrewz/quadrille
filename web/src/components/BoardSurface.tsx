import React, { useCallback, useEffect, useMemo, useRef, useState } from 'react';
import {
  BOARD_LOGICAL_COLS,
  BOARD_LOGICAL_ROWS,
  CardRef,
  Command,
  PlayerView,
  Position,
  Seat,
  VisibleObject,
  cmd,
  detectLegacyPercentCoords,
  normalizeBoardPosition,
  resolveCard,
} from '../protocol';
import {
  tableStore,
  useDragMeta,
  useOptimisticPositions,
  useSelectedIds,
  useTableUi,
} from '../store/tableStore';
import { computeAutoStackGroups } from '../engine/autoLanes';
import { runOnCleanTap, startCardPointerGesture } from '../engine/usePointerDrag';
import { spreadWrappedLands } from '../engine/compactLayout';
import { sfx } from '../engine/sfx';
import { CardImageTier, CardTile } from './CardTile';
import { ContextMenuTarget } from './ContextMenu';

/**
 * Clean renderer interface for the battlefield surface.
 * Only this component would ever need swapping if a WebGL/PixiJS board renderer were added later.
 */
export interface BoardSurfaceProps {
  seat: Seat;
  objects: VisibleObject[];
  allPlayers: PlayerView[];
  catalog: ReadonlyMap<number, CardRef>;
  isSelf: boolean;
  canAct: boolean;
  mySeat: Seat | null;
  imageTier: CardImageTier;
  arrowAnchorScope?: 'main' | 'drawer';
  hiddenBasicLandIds?: ReadonlySet<number>;
  isRulesActive?: boolean;
  compact?: boolean;
  playableCardIds?: ReadonlySet<number>;
  playableCardLabels?: ReadonlyMap<number, string>;
  onRulesCardClick?: (obj: VisibleObject, card: CardRef | null, isPlayable: boolean) => void;
  attackingIds?: ReadonlySet<number>;
  blockingIds?: ReadonlySet<number>;
  legalTargetObjectIds?: ReadonlySet<number>;
  selectedTargetObjectId?: number | null;
  pendingPickMode: 'none' | 'attach' | 'arrow' | 'rules-target';
  turnEpoch?: number;
  onCommand: (c: Command) => number;
  onOpenContextMenu: (e: React.MouseEvent, target: ContextMenuTarget) => void;
  onPickTargetObject: (objectId: number) => void;
}

interface BoardMetrics {
  width: number;
  height: number;
  unitW: number;
  unitH: number;
  cardW: number;
  cardH: number;
  padX: number;
  padY: number;
  originX: number;
  effectiveCols: number;
}

interface RenderNode {
  obj: VisibleObject;
  pos: Position;
  zIndex: number;
  isAttached: boolean;
  stackCount: number;
  stackGroupKey?: string;
}

interface MarqueeBox {
  x1: number;
  y1: number;
  x2: number;
  y2: number;
}

const MTG_ASPECT = 63 / 88; // ~0.716 width / height

const handleToggleStackExpand = (gKey: string) => tableStore.toggleStackExpanded(gKey);

function clampSlotPx(pos: Position, metrics: BoardMetrics): { leftPx: number; topPx: number } {
  const leftPx = Math.min(
    Math.max(metrics.padX, metrics.padX + (pos.x - metrics.originX) * metrics.unitW),
    Math.max(metrics.padX, metrics.width - metrics.cardW - metrics.padX),
  );
  const topPx = Math.min(
    Math.max(metrics.padY, metrics.padY + pos.y * metrics.unitH),
    Math.max(metrics.padY, metrics.height - metrics.cardH - metrics.padY),
  );
  return { leftPx, topPx };
}

function computeBoardMetrics(
  width: number,
  height: number,
  isSelf: boolean,
  effectiveCols: number,
  originX: number,
): BoardMetrics {
  const padX = isSelf ? 18 : 10;
  const padY = isSelf ? 12 : 8;
  const innerW = Math.max(120, width - padX * 2);
  const innerH = Math.max(72, height - padY * 2);

  const cols = isSelf ? BOARD_LOGICAL_COLS : Math.max(5, Math.min(BOARD_LOGICAL_COLS, effectiveCols));
  const unitW = innerW / cols;
  const unitH = innerH / BOARD_LOGICAL_ROWS;

  // Viewport-derived card height caps so 5K displays render large, legible cards while laptops stay crisp
  const capH = isSelf
    ? Math.min(180, Math.max(126, Math.round(height * 0.44)))
    : Math.min(172, Math.max(96, Math.round(height * 0.48)));
  const maxCardH = Math.min(unitH * (isSelf ? 1.26 : 1.24), capH);
  const maxCardW = Math.min(unitW * (isSelf ? 1.06 : 1.04), maxCardH * MTG_ASPECT);
  const cardW = Math.max(isSelf ? 48 : 38, maxCardW);
  const cardH = Math.max(isSelf ? 67 : 53, cardW / MTG_ASPECT);

  return {
    width,
    height,
    unitW,
    unitH,
    cardW,
    cardH,
    padX,
    padY,
    originX: isSelf ? 0 : originX,
    effectiveCols: cols,
  };
}

export const BoardSurface: React.FC<BoardSurfaceProps> = React.memo(
  ({
    seat,
    objects,
    allPlayers,
    catalog,
    isSelf,
    canAct,
    mySeat,
    imageTier,
    arrowAnchorScope = 'main',
    hiddenBasicLandIds,
    isRulesActive = false,
    compact = false,
    playableCardIds,
    playableCardLabels,
    onRulesCardClick,
    attackingIds,
    blockingIds,
    legalTargetObjectIds,
    selectedTargetObjectId = null,
    pendingPickMode,
    turnEpoch = 0,
    onCommand,
    onOpenContextMenu,
    onPickTargetObject,
  }) => {
    const containerRef = useRef<HTMLDivElement | null>(null);
    const activeMarqueeCleanupRef = useRef<(() => void) | null>(null);
    const [size, setSize] = useState<{ w: number; h: number }>({ w: 680, h: isSelf ? 240 : 160 });
    const [marquee, setMarquee] = useState<MarqueeBox | null>(null);
    const [attackMenuOpen, setAttackMenuOpen] = useState(false);

    const selectedIds = useSelectedIds();
    const optimistic = useOptimisticPositions();
    const drag = useDragMeta();
    const ui = useTableUi();

    useEffect(() => {
      return () => {
        activeMarqueeCleanupRef.current?.();
        activeMarqueeCleanupRef.current = null;
      };
    }, []);

    useEffect(() => {
      const el = containerRef.current;
      if (!el) return;
      const update = () => {
        const r = el.getBoundingClientRect();
        if (r.width > 10 && r.height > 10) {
          setSize((prev) =>
            Math.abs(prev.w - r.width) < 1 && Math.abs(prev.h - r.height) < 1
              ? prev
              : { w: r.width, h: r.height },
          );
        }
      };
      update();
      const ro = new ResizeObserver(update);
      ro.observe(el);
      return () => ro.disconnect();
    }, []);

    const isLegacy = useMemo(() => detectLegacyPercentCoords(objects), [objects]);
    const oppFitRef = useRef<{ cols: number; originX: number; lastTurn: number }>({
      cols: 6,
      originX: 0,
      lastTurn: -1,
    });

    // Build structured layout nodes: host sorting, attached card tucking, and identical-card stacking
    const renderNodes = useMemo<RenderNode[]>(() => {
      const byId = new Map<number, VisibleObject>();
      const childrenByHost = new Map<number, VisibleObject[]>();
      for (const o of objects) {
        byId.set(o.id, o);
      }
      for (const o of objects) {
        if (o.attached_to !== null && byId.has(o.attached_to)) {
          const list = childrenByHost.get(o.attached_to) ?? [];
          list.push(o);
          childrenByHost.set(o.attached_to, list);
        }
      }

      // Auto-stack identical untapped tokens or basic lands, excluding combat/playable/targetable permanents
      const stackableObjects =
        attackingIds || blockingIds || playableCardIds || legalTargetObjectIds
          ? objects.filter(
              (o) =>
                !attackingIds?.has(o.id) &&
                !blockingIds?.has(o.id) &&
                !playableCardIds?.has(o.id) &&
                !legalTargetObjectIds?.has(o.id),
            )
          : objects;
      const { hiddenByStack, stackSizeForRep } = computeAutoStackGroups(
        stackableObjects,
        catalog,
        seat,
        ui.autoStackIdentical,
        ui.expandedStacks,
      );

      const resolvePos = (o: VisibleObject): Position => {
        const opt = optimistic.get(o.id);
        return opt ? opt.pos : normalizeBoardPosition(o.position, isLegacy);
      };

      const topLevel = objects
        .filter(
          (o) =>
            (o.attached_to === null || !byId.has(o.attached_to)) &&
            !hiddenByStack.has(o.id) &&
            !(hiddenBasicLandIds?.has(o.id) ?? false),
        )
        .sort((a, b) => (a.z_index ?? 0) - (b.z_index ?? 0) || a.id - b.id);

      const nodes: RenderNode[] = [];
      let baseZ = 10;

      const positions = compact && isRulesActive ? spreadWrappedLands(topLevel.map(resolvePos)) : null;
      for (const [index, host] of topLevel.entries()) {
        const hostPos = positions?.[index] ?? resolvePos(host);
        const kids = childrenByHost.get(host.id);
        const stackInfo = stackSizeForRep.get(host.id);

        if (kids && kids.length > 0) {
          // Render attached Auras/Equipment tucked cleanly behind/offset from their host
          kids.sort((a, b) => (a.z_index ?? 0) - (b.z_index ?? 0) || a.id - b.id);
          for (let i = 0; i < kids.length; i++) {
            const k = kids[i];
            const depth = kids.length - i;
            nodes.push({
              obj: k,
              pos: {
                x: Math.max(0, Math.min(BOARD_LOGICAL_COLS - 0.6, hostPos.x + depth * 0.14)),
                y: Math.max(0, hostPos.y - depth * 0.22),
              },
              zIndex: baseZ + i,
              isAttached: true,
              stackCount: k.stack_count ?? 1,
            });
          }
          baseZ += kids.length;
        }

        nodes.push({
          obj: host,
          pos: hostPos,
          zIndex: baseZ + 2,
          isAttached: false,
          stackCount: stackInfo ? stackInfo.count : host.stack_count ?? 1,
          stackGroupKey: stackInfo?.key,
        });
        baseZ += 4;
      }

      return nodes;
    }, [
      objects,
      catalog,
      optimistic,
      isLegacy,
      seat,
      ui.autoStackIdentical,
      ui.expandedStacks,
      hiddenBasicLandIds,
      compact,
      isRulesActive,
      attackingIds,
      blockingIds,
      playableCardIds,
      legalTargetObjectIds,
    ]);

    // Uniform content-fitted board scaling for opponent boards (preserves Manual coordinates!)
    // Re-fits cleanly on turn changes or when a permanent would overflow the current span;
    // frozen while dragging, marquee-selecting, or targeting to prevent layout churn.
    const { effectiveCols, originX } = useMemo(() => {
      if (isSelf) {
        return { effectiveCols: BOARD_LOGICAL_COLS, originX: 0 };
      }
      const prev = oppFitRef.current;
      // A newly opened opponent board needs its own fit even during targeting.
      if (prev.lastTurn !== -1 && (pendingPickMode !== 'none' || drag || marquee)) {
        return { effectiveCols: prev.cols, originX: prev.originX };
      }
      if (renderNodes.length === 0) {
        const next = { cols: 6, originX: 0, lastTurn: turnEpoch };
        oppFitRef.current = next;
        return { effectiveCols: next.cols, originX: next.originX };
      }
      let minX = BOARD_LOGICAL_COLS;
      let maxX = 0;
      for (const n of renderNodes) {
        if (n.pos.x < minX) minX = n.pos.x;
        if (n.pos.x > maxX) maxX = n.pos.x;
      }
      const desiredOrigin = Math.max(0, Math.floor(minX * 2) / 2);
      const span = maxX - desiredOrigin + 1.0;
      const desiredCols = Math.max(5, Math.min(BOARD_LOGICAL_COLS, Math.ceil(span + 0.6)));
      const clampedOrigin = Math.max(0, Math.min(BOARD_LOGICAL_COLS - desiredCols, desiredOrigin));

      const overflows =
        minX < prev.originX ||
        maxX + 0.9 > prev.originX + prev.cols;
      const turnChanged = prev.lastTurn !== turnEpoch;

      if (prev.lastTurn === -1 || overflows || turnChanged) {
        oppFitRef.current = { cols: desiredCols, originX: clampedOrigin, lastTurn: turnEpoch };
        return { effectiveCols: desiredCols, originX: clampedOrigin };
      }
      return { effectiveCols: prev.cols, originX: prev.originX };
    }, [isSelf, renderNodes, pendingPickMode, drag, marquee, turnEpoch]);

    const metrics = useMemo(
      () => computeBoardMetrics(size.w, size.h, isSelf, effectiveCols, originX),
      [size.w, size.h, isSelf, effectiveCols, originX],
    );
    const effectiveImageTier: CardImageTier =
      metrics.cardW >= 78 && imageTier === 'small' ? 'normal' : imageTier;

    const isDropActive = !isRulesActive && drag?.activeDropZone === `battlefield:${seat}`;

    // Multi-select marquee on empty battlefield felt (self board)
    const handleFeltPointerDown = (e: React.PointerEvent) => {
      if (e.button !== 0) return;
      if (e.target !== containerRef.current && !(e.target as HTMLElement).classList.contains('bf-lane-guide')) {
        return;
      }
      if (!e.shiftKey) {
        tableStore.clearSelection();
      }
      setAttackMenuOpen(false);
      if (!isSelf || !canAct || isRulesActive) return;

      const el = containerRef.current;
      if (!el) return;
      const rect = el.getBoundingClientRect();
      const startX = e.clientX - rect.left;
      const startY = e.clientY - rect.top;

      activeMarqueeCleanupRef.current?.();

      const cleanupMarquee = () => {
        window.removeEventListener('pointermove', onMove);
        window.removeEventListener('pointerup', onUp);
        window.removeEventListener('pointercancel', onCancel);
        window.removeEventListener('blur', onCancel);
        window.removeEventListener('keydown', onKeyDown);
        if (activeMarqueeCleanupRef.current === cleanupMarquee) {
          activeMarqueeCleanupRef.current = null;
        }
      };

      const onCancel = () => {
        cleanupMarquee();
        setMarquee(null);
      };

      const onKeyDown = (ev: KeyboardEvent) => {
        if (ev.key === 'Escape') {
          onCancel();
        }
      };

      const onMove = (ev: PointerEvent) => {
        const curX = Math.max(0, Math.min(rect.width, ev.clientX - rect.left));
        const curY = Math.max(0, Math.min(rect.height, ev.clientY - rect.top));
        if (Math.hypot(curX - startX, curY - startY) < 6) return;
        setMarquee({ x1: startX, y1: startY, x2: curX, y2: curY });
      };

      const onUp = (ev: PointerEvent) => {
        cleanupMarquee();
        const curX = Math.max(0, Math.min(rect.width, ev.clientX - rect.left));
        const curY = Math.max(0, Math.min(rect.height, ev.clientY - rect.top));
        setMarquee(null);

        if (Math.hypot(curX - startX, curY - startY) < 6) return;
        const left = Math.min(startX, curX);
        const right = Math.max(startX, curX);
        const top = Math.min(startY, curY);
        const bottom = Math.max(startY, curY);

        const hits: number[] = [];
        for (const node of renderNodes) {
          const { leftPx: cx, topPx: cy } = clampSlotPx(node.pos, metrics);
          const cr = cx + metrics.cardW;
          const cb = cy + metrics.cardH;
          if (cr >= left && cx <= right && cb >= top && cy <= bottom) {
            hits.push(node.obj.id);
          }
        }
        if (hits.length > 0) {
          tableStore.setSelectedMany(hits);
        }
      };

      activeMarqueeCleanupRef.current = cleanupMarquee;
      window.addEventListener('pointermove', onMove);
      window.addEventListener('pointerup', onUp);
      window.addEventListener('pointercancel', onCancel);
      window.addEventListener('blur', onCancel);
      window.addEventListener('keydown', onKeyDown);
    };

    const objectsRef = useRef<VisibleObject[]>(objects);
    objectsRef.current = objects;

    const cancelTap = useRef<(() => void) | null>(null);
    useEffect(() => () => cancelTap.current?.(), [seat]);

    const handleCardPointerDown = useCallback(
      (e: React.PointerEvent, obj: VisibleObject, card: CardRef | null) => {
        e.stopPropagation();
        if (pendingPickMode !== 'none' || isRulesActive) {
          if (e.button !== 0) return;
          const activate = () => {
            if (pendingPickMode !== 'none') {
              onPickTargetObject(obj.id);
              return;
            }
            tableStore.selectOnly(obj.id);
            if (isSelf && playableCardIds?.has(obj.id)) {
              onRulesCardClick?.(obj, card, true);
            }
          };
          // A swipe between opponents or a long-press to inspect must not lock a target or pay a cost.
          if (e.pointerType === 'mouse') activate();
          else {
            cancelTap.current?.();
            cancelTap.current = runOnCleanTap(e, activate);
          }
          return;
        }
        startCardPointerGesture({
          e,
          sourceKind: 'battlefield',
          sourceSeat: seat,
          obj,
          card,
          battlefieldObjects: objectsRef.current,
          mySeat,
          sendCommand: onCommand,
          onQuickClick: (pe) => {
            if (pe.shiftKey) {
              tableStore.toggleSelected(obj.id);
            } else {
              tableStore.selectOnly(obj.id);
              if (canAct && isSelf) {
                onCommand(cmd.bringToFront(obj.id));
              }
            }
          },
          onDoubleClick: () => {
            if (!canAct) return;
            tableStore.selectOnly(obj.id);
            const nextTapped = !obj.tapped;
            sfx.tap(nextTapped);
            onCommand(nextTapped ? cmd.tap(obj.id) : cmd.untap(obj.id));
          },
        });
      },
      [
        pendingPickMode,
        onPickTargetObject,
        isRulesActive,
        playableCardIds,
        onRulesCardClick,
        seat,
        mySeat,
        onCommand,
        canAct,
        isSelf,
      ],
    );

    const handleCardContextMenu = useCallback(
      (e: React.MouseEvent, obj: VisibleObject) => {
        e.preventDefault();
        e.stopPropagation();
        onOpenContextMenu(e, { kind: 'object', obj });
      },
      [onOpenContextMenu],
    );

    // Selected permanents belonging to this seat (for Bulk Action Bar)
    const selectedOnThisBoard = useMemo(() => {
      if (!isSelf || selectedIds.size < 2) return [];
      return objects.filter((o) => selectedIds.has(o.id));
    }, [isSelf, selectedIds, objects]);

    const otherPlayers = useMemo(
      () => allPlayers.filter((p) => p.seat !== seat),
      [allPlayers, seat],
    );

    const dropZoneId = `battlefield:${seat}`;

    return (
      <div
        ref={containerRef}
        className={`board-surface ${isSelf ? 'is-self' : 'is-opp'} ${isDropActive ? 'drop-hover' : ''}`}
        data-drop-zone={isRulesActive ? undefined : dropZoneId}
        data-unit-w={metrics.unitW.toFixed(2)}
        data-unit-h={metrics.unitH.toFixed(2)}
        data-card-w={metrics.cardW.toFixed(2)}
        data-card-h={metrics.cardH.toFixed(2)}
        data-pad-x={metrics.padX}
        data-pad-y={metrics.padY}
        data-origin-x={metrics.originX.toFixed(2)}
        onPointerDown={handleFeltPointerDown}
      >
        {/* Subtle 12×4 Quadrille Drafting Coordinates (Self Board) */}
        {isSelf && (
          <>
            <div className="bf-coord-cols" aria-hidden="true">
              {['A', 'B', 'C', 'D', 'E', 'F', 'G', 'H', 'I', 'J', 'K', 'L'].map((col) => (
                <span key={col}>{col}</span>
              ))}
            </div>
            <div className="bf-lane-labels" aria-hidden="true">
              <span className="bf-lane-label">L1</span>
              <span className="bf-lane-label">L2</span>
              <span className="bf-lane-label">L3</span>
            </div>
          </>
        )}

        {/* Subtle lane guides (creatures / artifacts-enchantments / lands) */}
        <div className="bf-lane-guide" style={{ top: '34%' }} />
        <div className="bf-lane-guide lands-guide" style={{ top: '68%' }} />

        {renderNodes.map((node) => {
          const obj = node.obj;
          const card = resolveCard(obj, catalog);
          const { leftPx, topPx } = clampSlotPx(node.pos, metrics);
          const isSelected = selectedIds.has(obj.id);
          const isDraggingOut =
            drag !== null && drag.sourceKind === 'battlefield' && drag.objectIdSet.has(obj.id);
          const anchorId = arrowAnchorScope === 'drawer' ? `drawer:obj:${obj.id}` : `obj:${obj.id}`;

          const isPlayableOnBoard = Boolean(isRulesActive && isSelf && playableCardIds?.has(obj.id));
          const targetHighlight: 'legal' | 'selected' | null =
            selectedTargetObjectId === obj.id
              ? 'selected'
              : legalTargetObjectIds?.has(obj.id)
                ? 'legal'
                : null;
          return (
            <div
              key={obj.id}
              className="bf-card-slot"
              style={{
                transform: `translate3d(${leftPx.toFixed(1)}px, ${topPx.toFixed(1)}px, 0)`,
                width: metrics.cardW,
                height: metrics.cardH,
                zIndex:
                  targetHighlight === 'selected'
                    ? node.zIndex + 260
                    : targetHighlight === 'legal'
                      ? node.zIndex + 220
                      : isSelected || (compact && isPlayableOnBoard)
                        ? node.zIndex + 200
                        : node.zIndex,
              }}
            >
              <CardTile
                obj={obj}
                card={card}
                catalog={catalog}
                size="fill"
                imageTier={effectiveImageTier}
                selected={isSelected}
                castableHint={isPlayableOnBoard && targetHighlight === null}
                castableLabel={playableCardLabels?.get(obj.id) ?? 'ACT'}
                playableGlow={isPlayableOnBoard && targetHighlight === null}
                targetHighlight={targetHighlight}
                combatRole={
                  attackingIds?.has(obj.id)
                    ? 'attacker'
                    : blockingIds?.has(obj.id)
                      ? 'blocker'
                      : null
                }
                isDraggingOut={isDraggingOut}
                isAttachedChild={node.isAttached}
                stackCount={node.stackCount}
                stackGroupKey={node.stackGroupKey}
                onToggleStackExpand={handleToggleStackExpand}
                arrowAnchorId={anchorId}
                onPointerDownObj={handleCardPointerDown}
                onContextMenuObj={handleCardContextMenu}
              />
            </div>
          );
        })}

        {/* Multi-select Marquee Rectangle */}
        {marquee && (
          <div
            className="bf-marquee"
            style={{
              left: Math.min(marquee.x1, marquee.x2),
              top: Math.min(marquee.y1, marquee.y2),
              width: Math.abs(marquee.x2 - marquee.x1),
              height: Math.abs(marquee.y2 - marquee.y1),
            }}
          />
        )}

        {/* Phase 5 Bulk Action Bar when 2+ permanents are selected (Manual Sandbox only) */}
        {!isRulesActive && selectedOnThisBoard.length >= 2 && canAct && (
          <div
            className="bulk-action-bar"
            onPointerDown={(e) => e.stopPropagation()}
          >
            <span className="bulk-count">{selectedOnThisBoard.length} selected</span>
            <button
              onClick={() => {
                const anyUntapped = selectedOnThisBoard.some((o) => !o.tapped);
                sfx.tap(anyUntapped);
                for (const o of selectedOnThisBoard) {
                  if (anyUntapped && !o.tapped) onCommand(cmd.tap(o.id));
                  else if (!anyUntapped && o.tapped) onCommand(cmd.untap(o.id));
                }
              }}
              title="Shortcut: T"
            >
              {selectedOnThisBoard.some((o) => !o.tapped) ? 'Tap All' : 'Untap All'}
            </button>
            {otherPlayers.length > 0 && (
              <div className="bulk-attack-wrap">
                <button
                  className="warn"
                  onClick={() => setAttackMenuOpen((v) => !v)}
                >
                  Attack ▾
                </button>
                {attackMenuOpen && (
                  <div className="bulk-attack-pop">
                    {otherPlayers.map((opp) => (
                      <button
                        key={opp.seat}
                        onClick={() => {
                          onCommand(
                            cmd.declareAttackers(
                              selectedOnThisBoard.map((o) => o.id),
                              opp.seat,
                            ),
                          );
                          sfx.attack();
                          setAttackMenuOpen(false);
                          tableStore.clearSelection();
                        }}
                      >
                        Attack {opp.name}
                      </button>
                    ))}
                  </div>
                )}
              </div>
            )}
            <button
              onClick={() => {
                for (const o of selectedOnThisBoard) {
                  onCommand(cmd.moveObject(o.id, ['Graveyard', o.owner]));
                }
                tableStore.clearSelection();
              }}
            >
              To GY
            </button>
            <button
              onClick={() => {
                for (const o of selectedOnThisBoard) {
                  onCommand(cmd.moveObject(o.id, ['Exile', o.owner]));
                }
                tableStore.clearSelection();
              }}
            >
              Exile
            </button>
            <button onClick={() => tableStore.clearSelection()}>✕</button>
          </div>
        )}
      </div>
    );
  },
);

BoardSurface.displayName = 'BoardSurface';
