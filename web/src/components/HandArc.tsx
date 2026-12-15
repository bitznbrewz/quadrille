import React, { useCallback, useEffect, useMemo, useRef, useState } from 'react';
import {
  CardRef,
  Command,
  PlayerView,
  Seat,
  VisibleObject,
  cmd,
  resolveCard,
} from '../protocol';
import { tableStore, useDragMeta } from '../store/tableStore';
import { springEngine } from '../engine/springs';
import { startCardPointerGesture } from '../engine/usePointerDrag';
import { sfx } from '../engine/sfx';
import { CardTile } from './CardTile';
import { ContextMenuTarget } from './ContextMenu';

interface HandArcProps {
  player: PlayerView;
  catalog: ReadonlyMap<number, CardRef>;
  castableIds: ReadonlySet<number>;
  mySeat: Seat | null;
  isRulesActive?: boolean;
  isMyPriority?: boolean;
  playableCardLabels?: ReadonlyMap<number, string>;
  onRulesCardClick?: (obj: VisibleObject, card: CardRef | null, isPlayable: boolean) => void;
  onCommand: (c: Command) => number;
  onOpenContextMenu: (e: React.MouseEvent, target: ContextMenuTarget) => void;
  onOpenLibraryModal: () => void;
}

interface SlotPose {
  x: number;
  y: number;
  rot: number;
  scale: number;
  zIndex: number;
}

/**
 * Compute responsive curved hand arc coordinates that scale smoothly
 * from 1 card up to 15+ cards without clipping or breaking overlap.
 */
function computeArcPose(
  idx: number,
  total: number,
  hoverIdx: number,
  containerWidth: number,
  cardW: number,
  liftPlayable = false,
): SlotPose {
  if (total <= 0) return { x: 0, y: 0, rot: 0, scale: 1, zIndex: 10 };

  const mid = (total - 1) / 2;
  const rel = idx - mid;

  // Dynamically tighten spacing & arc as hand grows from 1 -> 15+ cards
  const usableW = Math.max(240, containerWidth - cardW - 44);
  const idealStep = total <= 5 ? cardW * 0.96 : total <= 9 ? cardW * 0.78 : cardW * 0.56;
  const step = total <= 1 ? 0 : Math.min(idealStep, usableW / Math.max(1, total - 1));

  // Total angular fan stays pleasant (~22 deg max total spread) even with 18 cards
  const maxHalfArcDeg = total <= 3 ? 5 : total <= 7 ? 10 : 14;
  const rotPerStep = total <= 1 ? 0 : Math.min(3.5, maxHalfArcDeg / Math.max(1, mid));
  const maxDip = total <= 2 ? 0 : Math.min(10, total <= 6 ? 7 : 10);
  const dipFactor = mid > 0 ? maxDip / (mid * mid) : 0;

  let x = rel * step - cardW * 0.5;
  // Arch center cards gently upward so outer cards sit flush at y = 0 (never clipped below viewport)
  let y = rel * rel * dipFactor - maxDip - (liftPlayable ? 8 : 0);
  let rot = rel * rotPerStep;
  let scale = total > 11 ? 0.92 : 1;
  let zIndex = 30 + idx;

  if (hoverIdx >= 0 && hoverIdx < total) {
    if (idx === hoverIdx) {
      y = -maxDip - 10;
      rot = 0;
      scale = 1.04;
      zIndex = 95;
    } else {
      const dist = Math.abs(idx - hoverIdx);
      const pushBase = total > 10 ? 34 : 24;
      const push = (idx < hoverIdx ? -pushBase : pushBase) / Math.max(1, dist * 0.65);
      x += push;
    }
  }

  return { x, y, rot, scale, zIndex };
}

export const HandArc: React.FC<HandArcProps> = React.memo(
  ({
    player,
    catalog,
    castableIds,
    mySeat,
    isRulesActive = false,
    isMyPriority = false,
    playableCardLabels,
    onRulesCardClick,
    onCommand,
    onOpenContextMenu,
    onOpenLibraryModal,
  }) => {
    const arcRef = useRef<HTMLDivElement | null>(null);
    const slotRefs = useRef(new Map<number, HTMLDivElement>());
    const prevIdsRef = useRef<Set<number>>(new Set());
    const hoverIdxRef = useRef<number>(-1);
    const [arcSize, setArcSize] = useState({ w: 720, h: 150 });
    const drag = useDragMeta();

    const orderedHand = useMemo<VisibleObject[]>(() => {
      const list = [...player.hand];
      const hasIndices = list.some((o) => o.hand_index !== undefined && o.hand_index !== null);
      if (hasIndices) {
        list.sort((a, b) => (a.hand_index ?? 9999) - (b.hand_index ?? 9999) || a.id - b.id);
      }
      return list;
    }, [player.hand]);

    const handOrderIds = useMemo(() => orderedHand.map((o) => o.id), [orderedHand]);

    // Scale card size cleanly with stage height so hover + CAST tab always stay below .hand-toolbar
    const maxCardH = Math.max(96, Math.min(134, Math.floor(arcSize.h - 16)));
    const baseCardW = orderedHand.length > 12 ? 86 : 96;
    const cardW = Math.min(baseCardW, Math.round(maxCardH * (63 / 88)));
    const cardH = Math.round(cardW * (88 / 63));

    useEffect(() => {
      const el = arcRef.current;
      if (!el) return;
      const update = () => {
        const rect = el.getBoundingClientRect();
        if (rect.width > 100 && rect.height > 80) {
          setArcSize((prev) =>
            Math.abs(prev.w - rect.width) < 1 && Math.abs(prev.h - rect.height) < 1
              ? prev
              : { w: rect.width, h: rect.height },
          );
        }
      };
      update();
      const ro = new ResizeObserver(update);
      ro.observe(el);
      return () => ro.disconnect();
    }, []);

    // Update all hand card spring targets imperatively -> zero React re-render on hover!
    const syncArcSprings = useCallback(
      (snap = false) => {
        const n = orderedHand.length;
        const hoverIdx = hoverIdxRef.current;
        for (let i = 0; i < n; i++) {
          const obj = orderedHand[i];
          const el = slotRefs.current.get(obj.id) ?? null;
          const liftPlayable = isRulesActive && castableIds.has(obj.id);
          const pose = computeArcPose(i, n, hoverIdx, arcSize.w, cardW, liftPlayable);
          const key = `hand:${obj.id}`;
          if (el) {
            el.style.zIndex = String(pose.zIndex);
          }
          if (snap) {
            springEngine.attach(key, el, pose, { stiffness: 320, damping: 24 });
            springEngine.snap(key, pose);
          } else {
            springEngine.attach(key, el, pose, { stiffness: 320, damping: 24 });
            springEngine.setTarget(key, pose, { stiffness: 320, damping: 24 });
          }
        }
      },
      [orderedHand, arcSize.w, cardW, isRulesActive, castableIds],
    );

    useEffect(() => {
      const currentIds = new Set(orderedHand.map((o) => o.id));
      let handChanged = currentIds.size !== prevIdsRef.current.size;
      prevIdsRef.current.forEach((id) => {
        if (!currentIds.has(id)) {
          springEngine.detach(`hand:${id}`);
          handChanged = true;
        }
      });
      if (handChanged && hoverIdxRef.current !== -1) {
        hoverIdxRef.current = -1;
      }
      prevIdsRef.current = currentIds;
    }, [orderedHand]);

    useEffect(() => {
      syncArcSprings(false);
    }, [syncArcSprings]);

    useEffect(() => {
      return () => {
        prevIdsRef.current.forEach((id) => springEngine.detach(`hand:${id}`));
        prevIdsRef.current = new Set();
      };
    }, []);

    const handOrderIdsRef = useRef<number[]>(handOrderIds);
    handOrderIdsRef.current = handOrderIds;

    const handleCardPointerDown = useCallback(
      (e: React.PointerEvent, obj: VisibleObject, card: CardRef | null) => {
        e.stopPropagation();
        if (isRulesActive) {
          if (e.button !== 0) return;
          const isPlayable = castableIds.has(obj.id);
          onRulesCardClick?.(obj, card, isPlayable);
          return;
        }
        startCardPointerGesture({
          e,
          sourceKind: 'hand',
          sourceSeat: player.seat,
          obj,
          card,
          handOrder: handOrderIdsRef.current,
          mySeat,
          sendCommand: onCommand,
          onDoubleClick: () => {
            if (mySeat === null) return;
            if (card?.is_land) {
              sfx.drop();
              onCommand(
                cmd.moveObject(obj.id, ['Battlefield', { seat: player.seat, position: null }], false),
              );
            } else {
              sfx.cast();
              onCommand(cmd.cast(obj.id));
            }
          },
        });
      },
      [isRulesActive, castableIds, onRulesCardClick, player.seat, mySeat, onCommand],
    );

    const handleCardContextMenu = useCallback(
      (e: React.MouseEvent, obj: VisibleObject) => {
        e.preventDefault();
        e.stopPropagation();
        onOpenContextMenu(e, { kind: 'object', obj });
      },
      [onOpenContextMenu],
    );

    const castableInHandCount = useMemo(
      () => orderedHand.filter((o) => castableIds.has(o.id)).length,
      [orderedHand, castableIds],
    );

    const isHandDropActive = drag?.activeDropZone === `hand:${player.seat}`;
    const reorderTargetIdx =
      drag?.sourceKind === 'hand' && drag.activeDropZone === `hand:${player.seat}`
        ? drag.handReorderIndex
        : null;

    return (
      <div
        className={`hand-dock ${isHandDropActive ? 'drop-hover' : ''}`}
        data-drop-zone={`hand:${player.seat}`}
        onContextMenu={(e) => {
          e.preventDefault();
          onOpenContextMenu(e, { kind: 'hand', seat: player.seat });
        }}
      >
        <div className="hand-toolbar">
          <strong className="hand-title">Hand ({orderedHand.length})</strong>
          {castableInHandCount > 0 && (
            <span className="hand-cast-pill">
              {castableInHandCount} {isRulesActive ? 'playable' : 'castable'}
            </span>
          )}
          {!isRulesActive ? (
            <>
              <button onClick={() => { sfx.draw(); onCommand(cmd.draw(player.seat, 1)); }} title="Shortcut: D">
                Draw
              </button>
              <button onClick={() => onCommand(cmd.shuffle(player.seat))} title="Shortcut: S">
                Shuffle
              </button>
              <button
                onClick={() => {
                  onCommand(cmd.searchLibrary());
                  onOpenLibraryModal();
                }}
              >
                Search
              </button>
              <button
                onClick={() => {
                  const n = parseInt(window.prompt('Look at top N cards:', '3') ?? '', 10);
                  if (!Number.isNaN(n) && n > 0) {
                    onCommand(cmd.lookTopLibrary(n));
                    onOpenLibraryModal();
                  }
                }}
              >
                Look Top
              </button>
              <button onClick={() => onCommand(cmd.mulligan(false))}>Mulligan</button>
              <button onClick={() => onCommand(cmd.revealHand(['Everyone']))}>Reveal</button>
              <span className="hand-hint-inline">
                Drag to reorder, play, or cast upward • Double-click to play/cast • Right-click for actions
              </span>
            </>
          ) : (
            <span className="hand-hint-inline">
              {isMyPriority
                ? castableInHandCount > 0
                  ? 'Click any highlighted card to play or cast • Hover to inspect'
                  : 'No legal plays from hand right now • Pass priority (Space)'
                : 'Rules-Enforced Mode • Hover any card to inspect'}
            </span>
          )}
        </div>

        <div ref={arcRef} className="hand-arc-stage">
          {orderedHand.length === 0 ? (
            <div className="hand-empty-note">
              {isRulesActive
                ? 'Hand is empty.'
                : 'Hand is empty — import a deck or draw from your library.'}
            </div>
          ) : (
            orderedHand.map((obj, idx) => {
              const card = resolveCard(obj, catalog);
              const isCastable = castableIds.has(obj.id);
              const badgeLabel =
                playableCardLabels?.get(obj.id) ?? (card?.is_land ? 'LAND' : 'CAST');
              const isDraggingOut = drag?.sourceKind === 'hand' && drag.primaryObjectId === obj.id;
              const isReorderSlot = reorderTargetIdx === idx;
              const isDimmed = isRulesActive && isMyPriority && !isCastable;

              return (
                <div
                  key={obj.id}
                  ref={(el) => {
                    if (el) {
                      slotRefs.current.set(obj.id, el);
                      const pose = computeArcPose(
                        idx,
                        orderedHand.length,
                        hoverIdxRef.current,
                        arcSize.w,
                        cardW,
                        isRulesActive && isCastable,
                      );
                      springEngine.attach(`hand:${obj.id}`, el, pose, { stiffness: 320, damping: 24 });
                    } else {
                      slotRefs.current.delete(obj.id);
                    }
                  }}
                  className={`hand-arc-slot ${isReorderSlot ? 'reorder-target' : ''}`}
                  style={{ width: cardW, height: cardH }}
                  onPointerEnter={() => {
                    if (tableStore.getDrag()) return;
                    hoverIdxRef.current = idx;
                    sfx.hover();
                    syncArcSprings(false);
                  }}
                  onPointerLeave={() => {
                    if (hoverIdxRef.current === idx) {
                      hoverIdxRef.current = -1;
                      syncArcSprings(false);
                    }
                  }}
                >
                  <CardTile
                    obj={obj}
                    card={card}
                    catalog={catalog}
                    size="fill"
                    imageTier="normal"
                    castableHint={isCastable}
                    castableLabel={badgeLabel}
                    playableGlow={isRulesActive && isCastable}
                    dimmed={isDimmed}
                    isDraggingOut={isDraggingOut}
                    enableSpringTap={false}
                    onPointerDownObj={handleCardPointerDown}
                    onContextMenuObj={handleCardContextMenu}
                  />
                </div>
              );
            })
          )}
        </div>
      </div>
    );
  },
);

HandArc.displayName = 'HandArc';
