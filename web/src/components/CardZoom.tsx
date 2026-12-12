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

  const { card, activeFace: activeIdx, obj, anchorX } = hovered;
  const face = activeFace(card, activeIdx);
  const largeImg = faceImageUrl(face, 'large');
  const otherFace = card.faces.length > 1 ? card.faces[(activeIdx + 1) % card.faces.length] : null;
  const counters = obj ? Object.entries(obj.counters) : [];
  const dockLeft = anchorX !== undefined && anchorX > window.innerWidth * 0.56;

  return (
    <div className={`card-zoom ${dockLeft ? 'dock-left' : 'dock-right'}`}>
      {largeImg ? (
        <img
          src={largeImg}
          alt={face.name}
          crossOrigin="anonymous"
          decoding="async"
          draggable={false}
        />
      ) : (
        <div className="card-zoom-fallback">
          <div style={{ display: 'flex', justifyContent: 'space-between', gap: 6 }}>
            <strong>{face.name}</strong>
            <span>{face.mana_cost}</span>
          </div>
          <div style={{ color: '#93c5fd', fontSize: 11, marginTop: 4 }}>{face.type_line}</div>
        </div>
      )}
      <div className="card-zoom-meta">
        <div style={{ display: 'flex', justifyContent: 'space-between', gap: 6, fontWeight: 700, color: '#fef3c7' }}>
          <span>{face.name}</span>
          <span style={{ color: '#93c5fd', flexShrink: 0 }}>{face.mana_cost}</span>
        </div>
        <div style={{ color: '#94a3b8', fontSize: 11 }}>{face.type_line}</div>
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
