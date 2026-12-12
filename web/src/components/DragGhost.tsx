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
            <div className="card-back-emblem">Q</div>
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
