import React from 'react';
import { activeFace, faceImageUrl } from '../protocol';
import { HoverState, useHoveredCard } from '../store/tableStore';

/**
 * Isolated Hover Card Zoom Preview.
 * Subscribes directly to the store's `hover` channel so hovering any card
 * NEVER re-renders App, BoardSurface, PlayerArea, or CardTile!
 *
 * Compact form factors use fitted layouts instead of the desktop side dock:
 *  - `compact-portrait` (~375pt cover screen): centered, viewport-clamped column.
 *  - `compact-wide` (~530pt-tall inner screen): side-by-side image + text so the
 *    full card never clips below the fold.
 */
export const CardZoom: React.FC<{
  formFactor?: 'desktop' | 'compact-wide' | 'compact-portrait';
}> = ({ formFactor = 'desktop' }) => {
  const hovered = useHoveredCard();
  if (!hovered) return null;

  const isCompact = formFactor !== 'desktop';
  const { anchorX, modalRect } = hovered;
  const dockLeft = anchorX !== undefined && anchorX > window.innerWidth * 0.56;

  // When hovering a card inside an open modal (e.g. Graveyard / Exile / Library),
  // dock the preview right beside the modal window at eye level when space allows.
  let modalStyle: React.CSSProperties | undefined;
  if (modalRect && !isCompact) {
    const zoomWidth = 262;
    const gap = 14;
    const margin = 16;
    const vw = window.innerWidth;
    const vh = window.innerHeight;
    let left: number | null = null;
    if (modalRect.right + gap + zoomWidth + margin <= vw) {
      left = Math.round(modalRect.right + gap);
    } else if (modalRect.left - gap - zoomWidth >= margin) {
      left = Math.round(modalRect.left - gap - zoomWidth);
    }
    if (left !== null) {
      const estimatedH = 490;
      const modalMidY = (modalRect.top + modalRect.bottom) / 2;
      const top = Math.max(
        margin,
        Math.min(Math.max(margin, vh - estimatedH - margin), Math.round(modalMidY - estimatedH / 2)),
      );
      modalStyle = { left, top, right: 'auto' };
    }
  }

  return (
    <div
      className={`card-zoom ${modalStyle ? 'dock-modal' : dockLeft ? 'dock-left' : 'dock-right'} ${
        isCompact ? `is-${formFactor}` : ''
      }`}
      style={modalStyle}
    >
      <CardPreview {...hovered} />
    </div>
  );
};

export const CardPreview: React.FC<Pick<HoverState, 'card' | 'activeFace' | 'obj'>> = ({
  card, activeFace: activeIdx, obj,
}) => {
  const face = activeFace(card, activeIdx);
  const largeImg = faceImageUrl(face, 'large') ?? face.art_crop_uri;
  const [failed, setFailed] = React.useState<string | null>(null);
  const otherFace = card.faces.length > 1 ? card.faces[(activeIdx + 1) % card.faces.length] : null;
  const counters = obj ? Object.entries(obj.counters) : [];
  return (
    <>
      {largeImg && largeImg !== failed ? (
        <img
          key={largeImg}
          src={largeImg}
          onError={() => setFailed(largeImg)}
          alt={face.name}
          crossOrigin="anonymous"
          decoding="async"
          draggable={false}
        />
      ) : (
        <div className="card-zoom-fallback">
          <div className="card-zoom-title-row">
            <strong>{face.name}</strong>
            <span className="card-zoom-cost">{face.mana_cost}</span>
          </div>
          <div className="card-zoom-type" style={{ marginTop: 4 }}>{face.type_line}</div>
        </div>
      )}
      <div className="card-zoom-meta">
        <div className="card-zoom-title-row">
          <span>{face.name}</span>
          <span className="card-zoom-cost">{face.mana_cost}</span>
        </div>
        <div className="card-zoom-type">{face.type_line}</div>
        {face.oracle_text && <div className="card-zoom-oracle">{face.oracle_text}</div>}
        <div className="card-zoom-stats">
          {face.power !== null && face.toughness !== null && (
            <span className="zoom-stat-pill">
              {face.power}/{face.toughness}
            </span>
          )}
          {face.loyalty && <span className="zoom-stat-pill loyalty">Loyalty {face.loyalty}</span>}
          {obj?.stack_count && obj.stack_count > 1 && (
            <span className="zoom-stat-pill qty">Stack ×{obj.stack_count}</span>
          )}
        </div>
        {otherFace && (
          <div className="card-zoom-other">
            <strong>{activeIdx === 0 ? 'Back face' : 'Front face'}:</strong> {otherFace.name} ({otherFace.type_line})
          </div>
        )}
        {counters.length > 0 && (
          <div className="card-zoom-counters">
            Counters: {counters.map(([k, v]) => `${k} (${v})`).join(', ')}
          </div>
        )}
        {obj?.note && <div className="card-zoom-note">Note: {obj.note}</div>}
      </div>
    </>
  );
};
