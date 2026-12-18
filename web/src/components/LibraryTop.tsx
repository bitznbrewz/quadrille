import React, { useLayoutEffect, useRef, useState } from 'react';
import { activeFace, CardRef, faceImageUrl, PlayerView } from '../protocol';
import { HoverState, tableStore } from '../store/tableStore';
import { canHoverCard } from './CardTile';
import { CardPreview } from './CardZoom';

export interface LibraryPlay {
  label: string;
  description?: string;
  onPlay: () => void;
}

interface LibraryTopProps {
  card: CardRef;
  player: PlayerView;
  isSelf?: boolean;
  compact?: boolean;
  play?: LibraryPlay;
}

// Dismiss both hover and pinned inspection when the visible card changes.
export const LibraryTop: React.FC<LibraryTopProps> = (props) => {
  const { player, card } = props;
  const key = `${player.seat}:${player.library_count}:${card.scryfall_id ?? card.name}`;
  return <LibraryTopButton key={key} {...props} />;
};

const LibraryTopButton: React.FC<LibraryTopProps> = ({
  card, player, isSelf, compact, play,
}) => {
  const [inspecting, setInspecting] = useState(false);
  const [faceIndex, setFaceIndex] = useState(0);
  const [failed, setFailed] = useState<string | null>(null);
  const dialog = useRef<HTMLDialogElement>(null);
  const hover = useRef<HoverState | null>(null);
  const front = activeFace(card, 0);
  const image = compact
    ? front.art_crop_uri ?? faceImageUrl(front, 'small')
    : faceImageUrl(front, 'small') ?? front.art_crop_uri;
  const hasArt = image && image !== failed;
  const count = player.library_count;
  const owner = isSelf ? 'Your' : `${player.name}’s`;
  const privacy = player.revealed_library_top ? 'Revealed to everyone' : 'Only you can see this card';
  const title = `${owner} library (${count}) · Inspect ${card.name} · ${privacy}${play ? ' · ' + play.label : ''}`;

  const clearHover = () => {
    if (hover.current && tableStore.getHovered() === hover.current) tableStore.setHovered(null);
    hover.current = null;
  };
  useLayoutEffect(() => clearHover, []);
  useLayoutEffect(() => {
    const modal = dialog.current;
    if (!inspecting || !modal) return;
    if (modal.showModal) modal.showModal();
    else modal.open = true;
    return () => modal.close?.();
  }, [inspecting]);

  const dismiss = () => setInspecting(false);

  return (
    <>
      <button
        type="button"
        className={`library-pile ${compact ? 'zone-chip-btn' : 'zone-pile'} ${play ? 'is-rules-playable is-playable' : ''}`}
        aria-label={title}
        title={title}
        aria-haspopup="dialog"
        aria-expanded={inspecting}
        onPointerEnter={(e) => {
          if (!canHoverCard(e) || inspecting || tableStore.getDrag()) return;
          hover.current = { card, activeFace: 0, anchorX: e.clientX };
          tableStore.setHovered(hover.current);
        }}
        onPointerLeave={clearHover}
        onClick={(e) => {
          e.stopPropagation();
          clearHover();
          setFaceIndex(0);
          setInspecting(true);
        }}
      >
        {hasArt ? (
          <img
            className="library-top-art"
            src={image}
            alt={card.name}
            draggable={false}
            decoding="async"
            onError={() => setFailed(image)}
          />
        ) : (
          <span className="library-top-fallback">{card.name}</span>
        )}
        <span className="zone-pile-title">
          <span>Lib</span>
          <span className="zone-pile-count">{count}</span>
        </span>
        {play && <span className="cmd-cast-pill">PLAY</span>}
      </button>
      {inspecting && (
        <dialog
          className="library-inspector"
          aria-label={`Inspect ${card.name}`}
          ref={dialog}
          onCancel={dismiss}
          onKeyDown={(e) => {
            e.stopPropagation();
            if (e.key === 'Escape') dismiss();
          }}
          onClick={(e) => {
            e.stopPropagation();
            if (e.target === e.currentTarget) dismiss();
          }}
        >
          <div className="modal-box">
            <div className="modal-header">
              <div>
                <h2>{owner} library · {count}</h2>
                <span className="modal-muted-note">{privacy}</span>
              </div>
              <button type="button" onClick={dismiss}>Close</button>
            </div>
            <div className="modal-body">
              <CardPreview card={card} activeFace={faceIndex} />
            </div>
            {(card.faces.length > 1 || play) && (
              <div className="modal-footer">
                {play?.description && <span className="library-play-description">{play.description}</span>}
                {card.faces.length > 1 && (
                  <button type="button" onClick={() => setFaceIndex((faceIndex + 1) % card.faces.length)}>
                    {faceIndex === 0 ? 'Show back' : 'Show front'}
                  </button>
                )}
                {play && (
                  <button
                    type="button"
                    className="primary"
                    onClick={() => {
                      dismiss();
                      play.onPlay();
                    }}
                  >
                    {play.label}
                  </button>
                )}
              </div>
            )}
          </div>
        </dialog>
      )}
    </>
  );
};
