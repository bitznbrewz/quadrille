import React from 'react';
import { activeFace, faceImageUrl } from '../protocol';
import { useDragSession } from '../store/tableStore';

function describeDropAction(zone: string | null, count: number): string | null {
  if (!zone) return null;
  if (zone === 'stack') return 'Release to Cast onto Stack';
  if (zone.startsWith('battlefield:')) return count > 1 ? `Move ${count} cards` : 'Place on Battlefield';
  if (zone.startsWith('hand:')) return 'Reorder / Return to Hand';
  if (zone.startsWith('graveyard:')) return 'Send to Graveyard';
  if (zone.startsWith('exile:')) return 'Exile';
  if (zone.startsWith('command:')) return 'Command Zone';
  if (zone.startsWith('library:')) return 'Top of Library';
  return null;
}

/**
 * GPU-composited 2.5D velocity-tilted drag ghost.
 * Subscribes exclusively to the `drag` channel so pointer movement never re-renders the board.
 */
export const DragGhost: React.FC = () => {
  const drag = useDragSession();
  if (!drag) return null;

  const face = drag.card ? activeFace(drag.card, drag.activeFace) : null;
  const imgUrl = !drag.faceDown ? faceImageUrl(face, 'normal') : null;

  // Subtle velocity-driven 2.5D tilt clamped cleanly
  const tiltY = Math.max(-18, Math.min(18, drag.vx * 1.15));
  const tiltX = Math.max(-16, Math.min(16, -drag.vy * 0.95));
  const x = drag.clientX - Math.min(52, drag.grabOffsetX);
  const y = drag.clientY - Math.min(72, drag.grabOffsetY);

  const label = describeDropAction(drag.activeDropZone, drag.objectIds.length);

  return (
    <div
      className="drag-ghost-layer"
      style={{
        transform: `translate3d(${x.toFixed(1)}px, ${y.toFixed(1)}px, 0)`,
      }}
    >
      <div
        className={`drag-ghost-card ${drag.activeDropZone === 'stack' ? 'cast-glow' : ''}`}
        style={{
          transform: `perspective(900px) rotateX(${tiltX.toFixed(1)}deg) rotateY(${tiltY.toFixed(1)}deg) scale(1.06)`,
        }}
      >
        {drag.faceDown ? (
          <div className="card-back">
            <svg className="card-back-svg" viewBox="0 0 64 88" fill="none" aria-hidden="true">
              <rect x="4" y="4" width="56" height="80" rx="4" stroke="#d4a64e" strokeWidth="1.2" strokeOpacity="0.65" />
              <rect x="9" y="9" width="46" height="70" rx="2" stroke="#d4a64e" strokeWidth="0.8" strokeOpacity="0.35" />
              <polygon points="32,20 48,44 32,68 16,44" stroke="#d4a64e" strokeWidth="1.3" fill="rgba(212,166,78,0.08)" />
              <path d="M32 25L35.8 40.2L51 44L35.8 47.8L32 63L28.2 47.8L13 44L28.2 40.2Z" fill="#d4a64e" />
              <circle cx="32" cy="44" r="3" fill="#141311" stroke="#4ec29b" strokeWidth="1.2" />
            </svg>
          </div>
        ) : imgUrl ? (
          <img
            src={imgUrl}
            alt={face?.name ?? 'Card'}
            crossOrigin="anonymous"
            decoding="async"
            draggable={false}
          />
        ) : (
          <div className="card-text-frame">
            <div className="card-text-header">
              <span>{face?.name ?? drag.card?.name ?? 'Card'}</span>
            </div>
            <div className="card-text-type">{face?.type_line ?? drag.card?.type_line}</div>
          </div>
        )}

        {drag.objectIds.length > 1 && (
          <span className="drag-ghost-count">×{drag.objectIds.length}</span>
        )}
      </div>

      {label && <div className="drag-ghost-pill">{label}</div>}
    </div>
  );
};
