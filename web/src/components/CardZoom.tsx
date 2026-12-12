import React from 'react';
import { activeFace, CardRef, VisibleObject } from '../protocol';

interface CardZoomProps {
  hovered: { card: CardRef; activeFace: number; obj?: VisibleObject } | null;
}

export const CardZoom: React.FC<CardZoomProps> = ({ hovered }) => {
  if (!hovered) return null;
  const { card, activeFace: activeIdx, obj } = hovered;
  const face = activeFace(card, activeIdx);
  const otherFace = card.faces.length > 1 ? card.faces[(activeIdx + 1) % card.faces.length] : null;
  const counters = obj ? Object.entries(obj.counters) : [];

  return (
    <div className="card-zoom">
      {face.image_uri ? (
        <img src={face.image_uri} alt={face.name} />
      ) : (
        <div style={{ padding: '12px', background: '#172132', borderRadius: 8 }}>
          <strong>{face.name}</strong> {face.mana_cost}
          <div style={{ color: '#93a1b8', fontSize: 11, marginTop: 4 }}>{face.type_line}</div>
        </div>
      )}
      <div className="card-zoom-meta">
        <div style={{ display: 'flex', justifyContent: 'space-between', fontWeight: 700 }}>
          <span>{face.name}</span>
          <span>{face.mana_cost}</span>
        </div>
        <div style={{ color: '#93a1b8', fontSize: 11 }}>{face.type_line}</div>
        {face.oracle_text && <div className="card-zoom-oracle">{face.oracle_text}</div>}
        {face.power !== null && face.toughness !== null && (
          <div style={{ marginTop: 4, fontWeight: 700 }}>
            P/T: {face.power}/{face.toughness}
          </div>
        )}
        {face.loyalty && <div style={{ marginTop: 4, fontWeight: 700 }}>Loyalty: {face.loyalty}</div>}
        {otherFace && (
          <div style={{ marginTop: 6, paddingTop: 6, borderTop: '1px solid #2a3548', fontSize: 11 }}>
            <strong style={{ color: '#38bdf8' }}>Other face:</strong> {otherFace.name} ({otherFace.type_line})
          </div>
        )}
        {counters.length > 0 && (
          <div style={{ marginTop: 6, color: '#fcd34d', fontSize: 11 }}>
            Counters: {counters.map(([k, v]) => `${k} (${v})`).join(', ')}
          </div>
        )}
        {obj?.note && (
          <div style={{ marginTop: 4, color: '#93c5fd', fontSize: 11 }}>Note: {obj.note}</div>
        )}
      </div>
    </div>
  );
};
