import React, { useEffect, useId, useRef, useState } from 'react';
import {
  CardRef,
  VisibleObject,
  activeFace,
  faceImageUrl,
  resolveCard,
} from '../protocol';
import { objectStatusLabels, RulesBadges } from './RulesStatus';
import { springEngine } from '../engine/springs';
import { tableStore } from '../store/tableStore';
import { LONG_PRESS_INSPECT_MS } from '../engine/touchGestures';

// A touch can cause a synthetic mouse enter when a panel opens under the tap.
export function canHoverCard(e: React.PointerEvent): boolean {
  return e.pointerType !== 'touch' && window.matchMedia('(any-hover: hover)').matches;
}

export type CardImageTier = 'small' | 'normal' | 'large';

export interface CardTileProps {
  obj?: VisibleObject;
  card?: CardRef | null;
  catalog?: ReadonlyMap<number, CardRef>;
  size?: 'normal' | 'hand' | 'compact' | 'fill';
  imageTier?: CardImageTier;
  selected?: boolean;
  castableHint?: boolean;
  castableLabel?: string;
  playableGlow?: boolean;
  targetHighlight?: 'legal' | 'selected' | null;
  dimmed?: boolean;
  combatRole?: 'attacker' | 'blocker' | null;
  isDraggingOut?: boolean;
  isAttachedChild?: boolean;
  stackCount?: number;
  stackGroupKey?: string;
  onToggleStackExpand?: (groupKey: string) => void;
  arrowAnchorId?: string;
  enableSpringTap?: boolean;
  onPointerDown?: (e: React.PointerEvent) => void;
  onPointerDownObj?: (e: React.PointerEvent, obj: VisibleObject, card: CardRef | null) => void;
  onClick?: (e: React.MouseEvent) => void;
  onDoubleClick?: (e: React.MouseEvent) => void;
  onContextMenu?: (e: React.MouseEvent) => void;
  onContextMenuObj?: (e: React.MouseEvent, obj: VisibleObject) => void;
}

function getFrameToneClass(card: CardRef | null): string {
  if (!card) return 'tone-A';
  const mc = card.mana_cost || '';
  const tl = (card.type_line || '').toLowerCase();
  const colors = ['W', 'U', 'B', 'R', 'G'].filter((c) => mc.includes(`{${c}}`));
  if (colors.length > 1) return 'tone-M';
  if (colors.length === 1) return `tone-${colors[0]}`;
  if (tl.includes('land')) return 'tone-L';
  if (card.is_token) return 'tone-T';
  return 'tone-A';
}

export const CardTile: React.FC<CardTileProps> = React.memo(
  ({
    obj,
    card: directCard,
    catalog,
    size = 'normal',
    imageTier,
    selected = false,
    castableHint = false,
    castableLabel = 'CAST',
    playableGlow = false,
    targetHighlight = null,
    dimmed = false,
    combatRole = null,
    isDraggingOut = false,
    isAttachedChild = false,
    stackCount,
    stackGroupKey,
    onToggleStackExpand,
    arrowAnchorId,
    enableSpringTap = true,
    onPointerDown,
    onPointerDownObj,
    onClick,
    onDoubleClick,
    onContextMenu,
    onContextMenuObj,
  }) => {
    const uid = useId();
    const tileRef = useRef<HTMLDivElement | null>(null);
    const visualRef = useRef<HTMLDivElement | null>(null);
    const hasMountedRef = useRef(false);
    const longPressTimerRef = useRef<number | null>(null);
    const [imgLoadedUrl, setImgLoadedUrl] = useState<string | null>(null);
    const [imgFailedUrl, setImgFailedUrl] = useState<string | null>(null);

    const card = obj ? resolveCard(obj, catalog) : directCard ?? null;
    const faceDown = obj?.face_down ?? false;
    const activeIdx = obj?.active_face ?? 0;
    const face = card ? activeFace(card, activeIdx) : null;

    const effectiveTier: CardImageTier =
      imageTier ?? (size === 'compact' ? 'small' : 'normal');
    const imgUrl = !faceDown ? faceImageUrl(face, effectiveTier) : null;
    const showImg = Boolean(imgUrl && imgFailedUrl !== imgUrl);
    const isImgLoaded = Boolean(imgUrl && imgLoadedUrl === imgUrl);

    useEffect(() => {
      return () => {
        if (longPressTimerRef.current !== null) {
          window.clearTimeout(longPressTimerRef.current);
          longPressTimerRef.current = null;
        }
        const cur = tableStore.getHovered();
        if (cur && ((obj && cur.obj?.id === obj.id) || (!obj && card && cur.card === card))) {
          tableStore.setHovered(null);
        }
      };
    }, [obj, card]);

    const tapped = obj?.tapped ?? false;
    const flipped = obj?.flipped ?? false;
    const targetRot = (tapped ? 90 : 0) + (flipped ? 180 : 0);
    const targetScale = tapped ? 0.94 : 1;

    // Spring-animated 90° tap / 180° flip on inner visual layer (keeps badges & P/T upright!)
    useEffect(() => {
      if (!enableSpringTap || !obj) return;
      const el = visualRef.current;
      if (!el) return;
      const key = `tile:${obj.id}:${uid}`;
      if (!hasMountedRef.current) {
        hasMountedRef.current = true;
        springEngine.attach(key, el, { rot: targetRot, scale: targetScale }, { stiffness: 360, damping: 22 });
      } else {
        springEngine.attach(key, el);
        springEngine.setTarget(key, { rot: targetRot, scale: targetScale }, { stiffness: 360, damping: 22 });
      }
    }, [enableSpringTap, obj?.id, uid, targetRot, targetScale]);

    useEffect(() => {
      if (!enableSpringTap || !obj) return;
      const key = `tile:${obj.id}:${uid}`;
      const el = visualRef.current;
      return () => {
        springEngine.detach(key, el);
      };
    }, [enableSpringTap, obj?.id, uid]);

    const effectiveStackCount = stackCount ?? obj?.stack_count ?? 1;
    const status = obj?.rules_status;
    const counterEntries = obj ? Object.entries(obj.counters).filter(([name]) =>
      !(name.toLowerCase() === 'time' && status?.suspended != null)
      && !(name.toLowerCase() === 'midway' && status?.midway.length),
    ) : [];

    const classes = ['card-tile', faceDown ? 'tone-A' : getFrameToneClass(card)];
    if (faceDown) classes.push('is-face-down');
    if (size === 'hand') classes.push('hand-size');
    if (size === 'compact') classes.push('compact');
    if (size === 'fill') classes.push('fill-size');
    if (!enableSpringTap && tapped) classes.push('tapped');
    if (!enableSpringTap && flipped) classes.push('flipped');
    if (tapped) classes.push('is-tapped');
    if (selected) classes.push('selected');
    if (castableHint) classes.push('castable-rim');
    if (playableGlow) classes.push('rules-playable');
    if (targetHighlight === 'legal') classes.push('rules-target-legal');
    if (targetHighlight === 'selected') classes.push('rules-target-selected');
    if (dimmed) classes.push('rules-dimmed');
    if (combatRole === 'attacker') classes.push('combat-attacker');
    if (combatRole === 'blocker') classes.push('combat-blocker');
    if (obj?.is_commander) classes.push('is-commander');
    if (isDraggingOut) classes.push('dragging-origin');
    if (isAttachedChild) classes.push('attached-child');

    const handlePointerEnter = (e: React.PointerEvent) => {
      if (!canHoverCard(e)) return;
      if (tableStore.getDrag()) return;
      if (card) {
        const modalEl = (e.currentTarget as HTMLElement | null)?.closest('.modal-box') as HTMLElement | null;
        const rect = modalEl ? modalEl.getBoundingClientRect() : null;
        tableStore.setHovered({
          card,
          activeFace: activeIdx,
          obj,
          anchorX: e.clientX,
          modalRect: rect
            ? { left: rect.left, right: rect.right, top: rect.top, bottom: rect.bottom }
            : undefined,
        });
      }
    };

    const handlePointerLeave = () => {
      if (longPressTimerRef.current !== null) {
        window.clearTimeout(longPressTimerRef.current);
        longPressTimerRef.current = null;
      }
      const cur = tableStore.getHovered();
      if (cur && ((obj && cur.obj?.id === obj.id) || (!obj && cur.card === card))) {
        tableStore.setHovered(null);
      }
    };

    const rawPointerDown =
      onPointerDown ??
      (onPointerDownObj && obj ? (e: React.PointerEvent) => onPointerDownObj(e, obj, card) : undefined);

    const handlePointerDown = (e: React.PointerEvent) => {
      if (e.pointerType === 'touch' && card) {
        const clientX = e.clientX;
        const modalEl = (e.currentTarget as HTMLElement | null)?.closest('.modal-box') as HTMLElement | null;
        const rect = modalEl ? modalEl.getBoundingClientRect() : null;
        if (longPressTimerRef.current !== null) {
          window.clearTimeout(longPressTimerRef.current);
        }
        longPressTimerRef.current = window.setTimeout(() => {
          // Touch capture keeps the pointer over the source tile during a drag.
          if (tableStore.getDrag()) return;
          tableStore.setHovered({
            card,
            activeFace: activeIdx,
            obj,
            anchorX: clientX,
            modalRect: rect
              ? { left: rect.left, right: rect.right, top: rect.top, bottom: rect.bottom }
              : undefined,
          });
        }, LONG_PRESS_INSPECT_MS);
      }
      rawPointerDown?.(e);
    };

    const handlePointerUpOrCancel = () => {
      if (longPressTimerRef.current !== null) {
        window.clearTimeout(longPressTimerRef.current);
        longPressTimerRef.current = null;
      }
    };

    const handleContextMenu =
      onContextMenu ??
      (onContextMenuObj && obj ? (e: React.MouseEvent) => onContextMenuObj(e, obj) : undefined);

    return (
      <div
        ref={tileRef}
        className={classes.join(' ')}
        data-arrow-anchor={arrowAnchorId}
        data-object-id={obj?.id}
        onPointerDown={handlePointerDown}
        onPointerUp={handlePointerUpOrCancel}
        onPointerCancel={handlePointerUpOrCancel}
        onClick={onClick}
        onDoubleClick={onDoubleClick}
        onContextMenu={handleContextMenu}
        onPointerEnter={handlePointerEnter}
        onPointerLeave={handlePointerLeave}
        title={[
          faceDown && !card ? 'Face-down card' : face?.name ?? card?.name,
          obj?.prepared_spell && `Prepared — ${obj.prepared_spell}`,
          ...objectStatusLabels(status),
        ].filter(Boolean).join(' · ')}
      >
        <div ref={visualRef} className="card-tile-visual">
          {faceDown ? (
            <div className="card-back">
              <svg className="card-back-svg" viewBox="0 0 64 88" fill="none" aria-hidden="true">
                <rect x="4" y="4" width="56" height="80" rx="4" stroke="#d4a64e" strokeWidth="1.2" strokeOpacity="0.65" />
                <rect x="9" y="9" width="46" height="70" rx="2" stroke="#d4a64e" strokeWidth="0.8" strokeOpacity="0.35" />
                <polygon points="32,20 48,44 32,68 16,44" stroke="#d4a64e" strokeWidth="1.3" fill="rgba(212,166,78,0.08)" />
                <path d="M32 25L35.8 40.2L51 44L35.8 47.8L32 63L28.2 47.8L13 44L28.2 40.2Z" fill="#d4a64e" />
                <circle cx="32" cy="44" r="3" fill="#141311" stroke="#4ec29b" strokeWidth="1.2" />
              </svg>
              {card && <div className="card-back-hint">{face?.name ?? card.name}</div>}
            </div>
          ) : (
            <>
              {(!showImg || !isImgLoaded) && (
                <div className={`card-text-frame ${card?.is_token ? 'token-frame' : ''}`}>
                  <div>
                    <div className="card-text-header">
                      <span className="card-text-name">{face?.name ?? card?.name ?? 'Card'}</span>
                      {face?.mana_cost && <span className="card-text-cost">{face.mana_cost}</span>}
                    </div>
                    <div className="card-text-type">{face?.type_line ?? card?.type_line}</div>
                    {face?.oracle_text && <div className="card-text-body">{face.oracle_text}</div>}
                  </div>
                  {face?.power !== null &&
                  face?.power !== undefined &&
                  face?.toughness !== null &&
                  face?.toughness !== undefined ? (
                    <div className="card-text-pt">
                      {face.power}/{face.toughness}
                    </div>
                  ) : face?.loyalty ? (
                    <div className="card-text-pt loyalty">L:{face.loyalty}</div>
                  ) : null}
                </div>
              )}
              {showImg && imgUrl && (
                <img
                  key={imgUrl}
                  src={imgUrl}
                  alt={face?.name ?? card?.name ?? 'Card'}
                  className={isImgLoaded ? 'card-art-img is-loaded' : 'card-art-img'}
                  crossOrigin="anonymous"
                  decoding="async"
                  draggable={false}
                  onLoad={() => setImgLoadedUrl(imgUrl)}
                  onError={() => setImgFailedUrl(imgUrl)}
                />
              )}
            </>
          )}
        </div>

        {castableHint && (
          <span className={`card-cast-tab ${castableLabel === 'LAND' ? 'is-land' : ''}`}>
            {castableLabel}
          </span>
        )}

        {obj && (
          <>
            <div className="card-overlay-badges">
              {status && <RulesBadges status={status} />}
              {obj.prepared_spell && (
                <span className="card-badge prepared" aria-label={`Prepared — ${obj.prepared_spell}`}>
                  PREPARED
                </span>
              )}
              {targetHighlight === 'selected' && <span className="card-badge target-picked">✓ TARGET</span>}
              {targetHighlight === 'legal' && <span className="card-badge target-legal">TARGET</span>}
              {combatRole === 'attacker' && <span className="card-badge atk">ATK</span>}
              {combatRole === 'blocker' && <span className="card-badge blk">BLK</span>}
              {obj.is_commander && <span className="card-badge cmd">CMDR</span>}
              {obj.does_not_untap && <span className="card-badge dnu">LOCKED</span>}
              {(obj.revealed_to_all || obj.revealed_to_seats.length > 0) && (
                <span className="card-badge revealed">REV</span>
              )}
              {counterEntries.map(([name, count]) => (
                <span key={name} className="card-badge counter">
                  {name === '+1/+1' ? `+${count}/+${count}` : name === '-1/-1' ? `-${count}/-${count}` : `${name}: ${count}`}
                </span>
              ))}
              {obj.note && <span className="card-badge note">{obj.note}</span>}
            </div>

            {tapped && <span className="card-tap-badge">TAP</span>}

            {effectiveStackCount > 1 && (
              <button
                type="button"
                className="card-stack-pill"
                title={
                  stackGroupKey
                    ? `${effectiveStackCount} identical cards stacked — click to expand`
                    : `Stack count: ${effectiveStackCount}`
                }
                onPointerDown={(e) => e.stopPropagation()}
                onClick={(e) => {
                  e.stopPropagation();
                  if (stackGroupKey && onToggleStackExpand) {
                    onToggleStackExpand(stackGroupKey);
                  }
                }}
              >
                ×{effectiveStackCount}
              </button>
            )}
          </>
        )}
      </div>
    );
  },
);

CardTile.displayName = 'CardTile';
