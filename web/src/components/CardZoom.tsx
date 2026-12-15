import React from 'react';
import { activeFace, faceImageUrl } from '../protocol';
import { useHoveredCard } from '../store/tableStore';

/**
 * Isolated Hover Card Zoom Preview.
 * Subscribes directly to the store's `hover` channel so hovering any card
 * NEVER re-renders App, BoardSurface, PlayerArea, or CardTile!
 */
export const CardZoom: React.FC = () => {
  const hovered = useHoveredCard();
  if (!hovered) return null;

  const { card, activeFace: activeIdx, obj, anchorX, modalRect } = hovered;
  const face = activeFace(card, activeIdx);
  const largeImg = faceImageUrl(face, 'large');
  const otherFace = card.faces.length > 1 ? card.faces[(activeIdx + 1) % card.faces.length] : null;
  const counters = obj ? Object.entries(obj.counters) : [];
  const dockLeft = anchorX !== undefined && anchorX > window.innerWidth * 0.56;

  // When hovering a card inside an open modal (e.g. Graveyard / Exile / Library),
  // dock the preview right beside the modal window at eye level when space allows.
  let modalStyle: React.CSSProperties | undefined;
  if (modalRect) {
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
      className={`card-zoom ${modalStyle ? 'dock-modal' : dockLeft ? 'dock-left' : 'dock-right'}`}
      style={modalStyle}
    >
      {largeImg ? (
        <img
          key={largeImg}
          src={largeImg}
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
            <strong>Back face:</strong> {otherFace.name} ({otherFace.type_line})
          </div>
        )}
        {counters.length > 0 && (
          <div className="card-zoom-counters">
            Counters: {counters.map(([k, v]) => `${k} (${v})`).join(', ')}
          </div>
        )}
        {obj?.note && <div className="card-zoom-note">Note: {obj.note}</div>}
      </div>
    </div>
  );
};
