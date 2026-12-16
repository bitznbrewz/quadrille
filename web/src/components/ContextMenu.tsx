import React, { useEffect, useRef } from 'react';
import {
  ArrowSource,
  CardRef,
  Command,
  PlayerView,
  Seat,
  VisibleObject,
  VisibleStackItem,
  cmd,
  resolveCard,
} from '../protocol';

export type ContextMenuTarget =
  | { kind: 'object'; obj: VisibleObject }
  | { kind: 'library'; seat: Seat; isSelf: boolean }
  | { kind: 'hand'; seat: Seat }
  | { kind: 'stack_item'; item: VisibleStackItem };

interface ContextMenuProps {
  x: number;
  y: number;
  target: ContextMenuTarget;
  mySeat: Seat | null;
  isRulesActive?: boolean;
  playableCardIds?: ReadonlySet<number>;
  onRulesCardClick?: (obj: VisibleObject, card: CardRef | null, isPlayable: boolean) => void;
  players: PlayerView[];
  catalog: ReadonlyMap<number, CardRef>;
  onClose: () => void;
  onCommand: (c: Command) => number | void;
  onStartAttach: (objectId: number) => void;
  onStartArrow: (source: ArrowSource, label: string) => void;
  onOpenLibraryLook: () => void;
}

export const ContextMenu: React.FC<ContextMenuProps> = ({
  x,
  y,
  target,
  mySeat,
  isRulesActive = false,
  playableCardIds,
  onRulesCardClick,
  players,
  catalog,
  onClose,
  onCommand,
  onStartAttach,
  onStartArrow,
  onOpenLibraryLook,
}) => {
  const ref = useRef<HTMLDivElement | null>(null);

  useEffect(() => {
    const onDown = (e: PointerEvent) => {
      if (ref.current && !ref.current.contains(e.target as Node)) {
        onClose();
      }
    };
    const onKey = (e: KeyboardEvent) => {
      if (e.key === 'Escape') onClose();
    };
    // pointerdown (capture) rather than mousedown: iOS Safari often synthesizes no
    // mousedown for taps on non-interactive surfaces, and card handlers stop propagation.
    window.addEventListener('pointerdown', onDown, true);
    window.addEventListener('keydown', onKey);
    return () => {
      window.removeEventListener('pointerdown', onDown, true);
      window.removeEventListener('keydown', onKey);
    };
  }, [onClose]);

  const clampedX = Math.max(8, Math.min(x, window.innerWidth - 245));
  const clampedY = Math.max(8, Math.min(y, window.innerHeight - 380));

  const run = (c: Command) => {
    onCommand(c);
    onClose();
  };

  if (mySeat === null) {
    return (
      <div ref={ref} className="ctx-menu" style={{ left: clampedX, top: clampedY }}>
        <div className="ctx-title">Spectator Mode</div>
        <div className="modal-muted-note" style={{ padding: '6px 8px' }}>
          Spectators have read-only access.
        </div>
      </div>
    );
  }

  if (isRulesActive) {
    if (target.kind === 'object') {
      const obj = target.obj;
      const card = resolveCard(obj, catalog);
      const cardName = obj.face_down && !card ? 'Face-down card' : card?.name ?? 'Card';
      const isPlayable = Boolean(playableCardIds?.has(obj.id));
      return (
        <div ref={ref} className="ctx-menu" style={{ left: clampedX, top: clampedY }}>
          <div className="ctx-title">{cardName}</div>
          {isPlayable ? (
            <button
              className="ctx-item"
              onClick={() => {
                onRulesCardClick?.(obj, card, true);
                onClose();
              }}
            >
              {obj.zone[0] === 'Battlefield'
                ? 'Activate Ability (CR Rules)'
                : card?.is_land
                  ? 'Play Land (CR Rules)'
                  : 'Cast Spell (CR Rules)'}
            </button>
          ) : (
            <div className="modal-muted-note" style={{ padding: '6px 8px' }}>
              Rules-Enforced Mode — click highlighted cards or use the priority/combat bar to act.
            </div>
          )}
        </div>
      );
    }
    return (
      <div ref={ref} className="ctx-menu" style={{ left: clampedX, top: clampedY }}>
        <div className="ctx-title">Rules-Enforced Mode</div>
        <div className="modal-muted-note" style={{ padding: '6px 8px' }}>
          Manual sandbox actions are disabled during an active CR Rules game.
        </div>
      </div>
    );
  }

  return (
    <div ref={ref} className="ctx-menu" style={{ left: clampedX, top: clampedY }}>
      {target.kind === 'object' && (() => {
        const obj = target.obj;
        const card = resolveCard(obj, catalog);
        const zoneKind = obj.zone[0];
        const cardName = obj.face_down && !card ? 'Face-down card' : card?.name ?? 'Card';
        const ownerSeat = obj.owner;
        const isPublicZone = zoneKind !== 'Hand' && zoneKind !== 'Library';

        return (
          <>
            <div className="ctx-title">{cardName}</div>

            {(zoneKind === 'Hand' || zoneKind === 'Command' || zoneKind === 'Exile' || zoneKind === 'Graveyard') && (
              <button className="ctx-item" onClick={() => run(cmd.cast(obj.id))}>
                Cast to Stack
              </button>
            )}

            {zoneKind === 'Battlefield' && (
              <>
                <button className="ctx-item" onClick={() => run(obj.tapped ? cmd.untap(obj.id) : cmd.tap(obj.id))}>
                  {obj.tapped ? 'Untap' : 'Tap'}
                </button>
                <button className="ctx-item" onClick={() => run(cmd.bringToFront(obj.id))}>
                  Bring to Front
                </button>
                <button
                  className="ctx-item"
                  onClick={() => run(cmd.setDoesNotUntap(obj.id, !obj.does_not_untap))}
                >
                  {obj.does_not_untap ? 'Allow automatic untap' : 'Does not untap'}
                </button>
                <button
                  className="ctx-item"
                  onClick={() => {
                    onStartArrow(['Object', obj.id], cardName);
                    onClose();
                  }}
                >
                  Draw attack / target arrow →
                </button>
                {players.length > 1 && (
                  <>
                    {players
                      .filter((p) => p.seat !== obj.controller)
                      .map((p) => (
                        <button
                          key={`atk-${p.seat}`}
                          className="ctx-item"
                          onClick={() => run(cmd.declareAttackers([obj.id], p.seat))}
                        >
                          ⚔ Attack {p.name}
                        </button>
                      ))}
                  </>
                )}
                <div className="ctx-sep" />
                <button className="ctx-item" onClick={() => run(cmd.adjustObjectCounter(obj.id, '+1/+1', 1))}>
                  +1/+1 Counter (+1)
                </button>
                <button className="ctx-item" onClick={() => run(cmd.adjustObjectCounter(obj.id, '+1/+1', -1))}>
                  +1/+1 Counter (-1)
                </button>
                <button className="ctx-item" onClick={() => run(cmd.adjustObjectCounter(obj.id, 'loyalty', 1))}>
                  Loyalty (+1)
                </button>
                <button className="ctx-item" onClick={() => run(cmd.adjustObjectCounter(obj.id, 'loyalty', -1))}>
                  Loyalty (-1)
                </button>
                <button
                  className="ctx-item"
                  onClick={() => {
                    const name = window.prompt('Counter name (e.g. charge, oil, stun, -1/-1):', 'charge');
                    if (!name) return;
                    const deltaStr = window.prompt(`Delta for "${name}" counters:`, '1');
                    if (!deltaStr) return;
                    const delta = parseInt(deltaStr, 10);
                    if (!Number.isNaN(delta)) run(cmd.adjustObjectCounter(obj.id, name, delta));
                  }}
                >
                  Custom counter…
                </button>
                <button
                  className="ctx-item"
                  onClick={() => {
                    const countStr = window.prompt(
                      `Set stack quantity for ${cardName}:`,
                      String(obj.stack_count ?? 1),
                    );
                    if (!countStr) return;
                    const n = parseInt(countStr, 10);
                    if (!Number.isNaN(n) && n >= 1) run(cmd.setStackCount(obj.id, n));
                  }}
                >
                  Set stack count (×{obj.stack_count ?? 1})…
                </button>
                <div className="ctx-sep" />
                <button
                  className="ctx-item"
                  onClick={() => {
                    onStartAttach(obj.id);
                    onClose();
                  }}
                >
                  Attach to permanent…
                </button>
                {obj.attached_to !== null && (
                  <button className="ctx-item" onClick={() => run(cmd.detach(obj.id))}>
                    Detach
                  </button>
                )}
                <button className="ctx-item" onClick={() => run(cmd.copyObject(obj.id))}>
                  Create token copy
                </button>
              </>
            )}

            {isPublicZone && (
              <>
                <div className="ctx-sep" />
                <button className="ctx-item" onClick={() => run(cmd.setFaceDown(obj.id, !obj.face_down))}>
                  {obj.face_down ? 'Turn face-up' : 'Turn face-down'}
                </button>
                <button className="ctx-item" onClick={() => run(cmd.transform(obj.id))}>
                  Transform (switch face)
                </button>
                <button className="ctx-item" onClick={() => run(cmd.flip(obj.id))}>
                  Flip 180°
                </button>
                <button
                  className="ctx-item"
                  onClick={() => {
                    const note = window.prompt('Card note (blank to clear):', obj.note);
                    if (note !== null) run(cmd.setNote(obj.id, note));
                  }}
                >
                  Edit note…
                </button>
                {players.length > 1 && (
                  <>
                    <div className="ctx-sep" />
                    {players
                      .filter((p) => p.seat !== obj.controller)
                      .map((p) => (
                        <button
                          key={p.seat}
                          className="ctx-item"
                          onClick={() => run(cmd.changeController(obj.id, p.seat))}
                        >
                          Give control to {p.name}
                        </button>
                      ))}
                  </>
                )}
              </>
            )}

            {zoneKind === 'Hand' && (
              <>
                <div className="ctx-sep" />
                <button
                  className="ctx-item"
                  onClick={() =>
                    run(cmd.moveObject(obj.id, ['Battlefield', { seat: mySeat, position: null }], false))
                  }
                >
                  Put onto Battlefield
                </button>
                <button
                  className="ctx-item"
                  onClick={() =>
                    run(cmd.moveObject(obj.id, ['Battlefield', { seat: mySeat, position: null }], true))
                  }
                >
                  Play face-down to Battlefield
                </button>
                <div className="ctx-sep" />
                <button className="ctx-item" onClick={() => run(cmd.revealObjects([obj.id], ['Everyone']))}>
                  Reveal to Everyone
                </button>
                {players
                  .filter((p) => p.seat !== mySeat)
                  .map((p) => (
                    <button
                      key={p.seat}
                      className="ctx-item"
                      onClick={() => run(cmd.revealObjects([obj.id], ['Seats', [p.seat]]))}
                    >
                      Reveal to {p.name}
                    </button>
                  ))}
                {(obj.revealed_to_all || obj.revealed_to_seats.length > 0) && (
                  <button className="ctx-item" onClick={() => run(cmd.hideReveal(obj.id))}>
                    Hide reveal
                  </button>
                )}
              </>
            )}

            <div className="ctx-sep" />
            {zoneKind !== 'Battlefield' && (
              <button
                className="ctx-item"
                onClick={() =>
                  run(cmd.moveObject(obj.id, ['Battlefield', { seat: mySeat, position: null }], false))
                }
              >
                Move to Battlefield
              </button>
            )}
            {zoneKind !== 'Hand' && (
              <button className="ctx-item" onClick={() => run(cmd.moveObject(obj.id, ['Hand', ownerSeat]))}>
                Move to Owner&apos;s Hand
              </button>
            )}
            {zoneKind !== 'Graveyard' && (
              <button className="ctx-item" onClick={() => run(cmd.moveObject(obj.id, ['Graveyard', ownerSeat]))}>
                Move to Graveyard
              </button>
            )}
            {zoneKind !== 'Exile' && (
              <button className="ctx-item" onClick={() => run(cmd.moveObject(obj.id, ['Exile', ownerSeat]))}>
                Move to Exile
              </button>
            )}
            {zoneKind !== 'Command' && (
              <button className="ctx-item" onClick={() => run(cmd.moveObject(obj.id, ['Command', ownerSeat]))}>
                Move to Command Zone
              </button>
            )}
            <button className="ctx-item" onClick={() => run(cmd.moveObject(obj.id, ['Library_top', ownerSeat]))}>
              Put on Top of Library
            </button>
            <button className="ctx-item" onClick={() => run(cmd.moveObject(obj.id, ['Library_bottom', ownerSeat]))}>
              Put on Bottom of Library
            </button>
            <button
              className="ctx-item"
              onClick={() => {
                const idxStr = window.prompt('Position from top (1 = top, 2 = second, ...):', '2');
                if (!idxStr) return;
                const n = parseInt(idxStr, 10);
                if (!Number.isNaN(n) && n >= 1) {
                  run(cmd.moveObject(obj.id, ['Library_index', { seat: ownerSeat, index: n - 1 }]));
                }
              }}
            >
              Put Nth from Top of Library…
            </button>

            {card?.is_token && (
              <>
                <div className="ctx-sep" />
                <button className="ctx-item danger" onClick={() => run(cmd.removeToken(obj.id))}>
                  Remove Token
                </button>
              </>
            )}
          </>
        );
      })()}

      {target.kind === 'library' && (
        <>
          <div className="ctx-title">Library Actions</div>
          {target.isSelf && (
            <>
              <button className="ctx-item" onClick={() => run(cmd.draw(target.seat, 1))}>
                Draw 1
              </button>
              <button
                className="ctx-item"
                onClick={() => {
                  const n = parseInt(window.prompt('Draw how many cards?', '3') ?? '', 10);
                  if (!Number.isNaN(n) && n > 0) run(cmd.draw(target.seat, n));
                }}
              >
                Draw N…
              </button>
              <button
                className="ctx-item"
                onClick={() => {
                  const n = parseInt(window.prompt('Look at top N cards:', '3') ?? '', 10);
                  if (!Number.isNaN(n) && n > 0) {
                    run(cmd.lookTopLibrary(n));
                    onOpenLibraryLook();
                  }
                }}
              >
                Look at Top N…
              </button>
              <button
                className="ctx-item"
                onClick={() => {
                  run(cmd.searchLibrary());
                  onOpenLibraryLook();
                }}
              >
                Search Library
              </button>
              <div className="ctx-sep" />
              <button className="ctx-item" onClick={() => run(cmd.mulligan(false))}>
                Mulligan (draw 7)
              </button>
              <button className="ctx-item" onClick={() => run(cmd.mulligan(true))}>
                Free Mulligan (draw 7)
              </button>
              <div className="ctx-sep" />
            </>
          )}
          <button className="ctx-item" onClick={() => run(cmd.shuffle(target.seat))}>
            Shuffle Library
          </button>
          <button className="ctx-item" onClick={() => run(cmd.mill(target.seat, 1))}>
            Mill 1
          </button>
          <button
            className="ctx-item"
            onClick={() => {
              const n = parseInt(window.prompt('Mill how many cards?', '3') ?? '', 10);
              if (!Number.isNaN(n) && n > 0) run(cmd.mill(target.seat, n));
            }}
          >
            Mill N…
          </button>
        </>
      )}

      {target.kind === 'hand' && (
        <>
          <div className="ctx-title">Hand Actions</div>
          <button className="ctx-item" onClick={() => run(cmd.revealHand(['Everyone']))}>
            Reveal Entire Hand to Everyone
          </button>
          {players
            .filter((p) => p.seat !== target.seat)
            .map((p) => (
              <button
                key={p.seat}
                className="ctx-item"
                onClick={() => run(cmd.revealHand(['Seats', [p.seat]]))}
              >
                Reveal Hand to {p.name}
              </button>
            ))}
          <div className="ctx-sep" />
          <button className="ctx-item" onClick={() => run(cmd.mulligan(false))}>
            Take Mulligan
          </button>
        </>
      )}

      {target.kind === 'stack_item' && (
        <>
          <div className="ctx-title">Stack: {target.item.label}</div>
          <button className="ctx-item" onClick={() => run(cmd.resolveTopOfStack())}>
            Resolve Top of Stack
          </button>
          <button
            className="ctx-item"
            onClick={() => {
              onStartArrow(['Stack_item', target.item.id], target.item.label);
              onClose();
            }}
          >
            Add target arrow →
          </button>
          <button className="ctx-item danger" onClick={() => run(cmd.counterStackItem(target.item.id))}>
            Counter this item
          </button>
        </>
      )}
    </div>
  );
};
