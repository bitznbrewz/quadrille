import React from 'react';
import { activeFace, CardRef, VisibleObject } from '../protocol';

interface CardTileProps {
  obj?: VisibleObject;
  card?: CardRef;
  size?: 'normal' | 'hand' | 'compact';
  selected?: boolean;
  castableHint?: boolean;
  draggable?: boolean;
  arrowAnchorId?: string;
  onClick?: (e: React.MouseEvent) => void;
  onDoubleClick?: (e: React.MouseEvent) => void;
  onContextMenu?: (e: React.MouseEvent) => void;
  onHover?: (item: { card: CardRef; activeFace: number; obj?: VisibleObject } | null) => void;
  onDragStart?: (e: React.DragEvent) => void;
}

export const CardTile: React.FC<CardTileProps> = ({
  obj,
  card: directCard,
  size = 'normal',
  selected = false,
  castableHint = false,
  draggable = false,
  arrowAnchorId,
  onClick,
  onDoubleClick,
  onContextMenu,
  onHover,
  onDragStart,
}) => {
  const card = obj ? obj.card : directCard ?? null;
  const faceDown = obj?.face_down ?? false;
  const activeIdx = obj?.active_face ?? 0;
  const face = card ? activeFace(card, activeIdx) : null;

  const classes = ['card-tile'];
  if (size === 'hand') classes.push('hand-size');
  if (size === 'compact') classes.push('compact');
  if (obj?.tapped) classes.push('tapped');
  if (obj?.flipped) classes.push('flipped');
  if (selected) classes.push('selected');
  if (castableHint) classes.push('castable-hint');
  if (obj?.is_commander) classes.push('is-commander');

  const counterEntries = obj ? Object.entries(obj.counters) : [];

  const handleMouseEnter = () => {
    if (onHover && card) {
      onHover({ card, activeFace: activeIdx, obj });
    }
  };

  const handleMouseLeave = () => {
    if (onHover) onHover(null);
  };

  return (
    <div
      className={classes.join(' ')}
      data-arrow-anchor={arrowAnchorId}
      draggable={draggable}
      onDragStart={onDragStart}
      onClick={onClick}
      onDoubleClick={onDoubleClick}
      onContextMenu={onContextMenu}
      onMouseEnter={handleMouseEnter}
      onMouseLeave={handleMouseLeave}
      title={faceDown && !card ? 'Face-down card' : face?.name ?? card?.name}
    >
      {faceDown ? (
        <div className="card-back">
          <div className="card-back-emblem">Q</div>
          {card && <div className="card-back-hint">{face?.name ?? card.name}</div>}
        </div>
      ) : face?.image_uri ? (
        <img src={face.image_uri} alt={face.name} loading="lazy" />
      ) : (
        <div className={`card-text-frame ${card?.is_token ? 'token-frame' : ''}`}>
          <div>
            <div className="card-text-header">
              <span>{face?.name ?? card?.name ?? 'Card'}</span>
              {face?.mana_cost && <span>{face.mana_cost}</span>}
            </div>
            <div className="card-text-type">{face?.type_line ?? card?.type_line}</div>
            {face?.oracle_text && <div className="card-text-body">{face.oracle_text}</div>}
          </div>
          {(face?.power !== null && face?.power !== undefined && face?.toughness !== null && face?.toughness !== undefined) ? (
            <div className="card-text-pt">
              {face.power}/{face.toughness}
            </div>
          ) : face?.loyalty ? (
            <div className="card-text-pt">L:{face.loyalty}</div>
          ) : null}
        </div>
      )}

      {obj && (
        <div className="card-overlay-badges">
          {castableHint && <span className="card-badge castable">CASTABLE</span>}
          {obj.is_commander && <span className="card-badge cmd">CMDR</span>}
          {obj.does_not_untap && <span className="card-badge dnu">NO UNTAP</span>}
          {obj.attached_to !== null && <span className="card-badge">ATT #{obj.attached_to}</span>}
          {(obj.revealed_to_all || obj.revealed_to_seats.length > 0) && (
            <span className="card-badge revealed">REV</span>
          )}
          {counterEntries.map(([name, count]) => (
            <span key={name} className="card-badge counter">
              {name}: {count}
            </span>
          ))}
          {obj.note && <span className="card-badge note">{obj.note}</span>}
        </div>
      )}
    </div>
  );
};
