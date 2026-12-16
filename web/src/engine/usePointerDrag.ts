import {
  BOARD_LOGICAL_COLS,
  BOARD_LOGICAL_ROWS,
  CardRef,
  Command,
  Position,
  Seat,
  VisibleObject,
  cmd,
  detectLegacyPercentCoords,
  normalizeBoardPosition,
} from '../protocol';
import { DragSession, tableStore } from '../store/tableStore';
import { sfx } from './sfx';
import { isCleanTap } from './touchGestures';

/**
 * Run `onTap` only if this pointer is released quickly without travelling.
 * Used on touch so that swiping across, or long-pressing (to inspect), a card
 * never accidentally casts it. Returns a cancel function (also run on window blur).
 */
export function runOnCleanTap(e: React.PointerEvent, onTap: () => void): () => void {
  const tile = e.currentTarget;
  const pointerId = e.pointerId;
  const startX = e.clientX;
  const startY = e.clientY;
  const startTs = performance.now();
  let released = false;
  const finish = () => {
    window.removeEventListener('pointermove', onMove, true);
    window.removeEventListener('pointerup', onUp, true);
    window.removeEventListener('pointercancel', onCancel, true);
    window.removeEventListener('blur', finish);
    window.removeEventListener('pointerdown', finish, true);
    tile.removeEventListener('click', onClick);
  };
  const onMove = (ev: PointerEvent) => {
    // Swiping out and back to the same card must not play it on release.
    if (ev.pointerId !== pointerId) return;
    if (!isCleanTap(ev.clientX - startX, ev.clientY - startY, performance.now() - startTs)) {
      finish();
    }
  };
  const onUp = (ev: PointerEvent) => {
    if (ev.pointerId !== pointerId) return;
    released = isCleanTap(ev.clientX - startX, ev.clientY - startY, performance.now() - startTs);
    if (!released) finish();
  };
  // Wait for the browser's click before closing the hand. Moving the card on
  // pointerup can retarget that click to a zone or Pass underneath it.
  const onClick = () => {
    finish();
    if (released) onTap();
  };
  const onCancel = (ev: PointerEvent) => {
    if (ev.pointerId === pointerId) finish();
  };
  window.addEventListener('pointermove', onMove, true);
  window.addEventListener('pointerup', onUp, true);
  window.addEventListener('pointercancel', onCancel, true);
  window.addEventListener('blur', finish);
  window.addEventListener('pointerdown', finish, true);
  tile.addEventListener('click', onClick);
  return finish;
}

const DRAG_THRESHOLD_PX = 5;

export interface StartCardDragParams {
  e: React.PointerEvent;
  sourceKind: 'battlefield' | 'hand' | 'command';
  sourceSeat: Seat;
  obj: VisibleObject;
  card: CardRef | null;
  /** All objects currently on this battlefield (for multi-select group drag). */
  battlefieldObjects?: VisibleObject[];
  /** Current ordered hand object IDs (for drag-to-reorder). */
  handOrder?: number[];
  mySeat: Seat | null;
  sendCommand: (c: Command) => number;
  onQuickClick?: (e: PointerEvent) => void;
  onDoubleClick?: () => void;
}

interface DropHit {
  zone: string;
  el: HTMLElement;
}

function findDropZoneAt(x: number, y: number): DropHit | null {
  const els = document.elementsFromPoint(x, y);
  for (let i = 0; i < els.length; i++) {
    const el = els[i] as HTMLElement;
    const dz = el.dataset?.dropZone;
    if (dz) {
      return { zone: dz, el };
    }
  }
  return null;
}

/** Convert pointer viewport coordinates into logical 0..12 x 0..4 board coordinates. */
function clientToLogicalBoardPos(bfEl: HTMLElement, clientX: number, clientY: number): Position {
  const rect = bfEl.getBoundingClientRect();
  const unitW = parseFloat(bfEl.dataset.unitW || '0') || rect.width / BOARD_LOGICAL_COLS;
  const unitH = parseFloat(bfEl.dataset.unitH || '0') || rect.height / BOARD_LOGICAL_ROWS;
  const cardW = parseFloat(bfEl.dataset.cardW || '0') || unitW * 0.92;
  const cardH = parseFloat(bfEl.dataset.cardH || '0') || unitH * 0.92;
  const padX = parseFloat(bfEl.dataset.padX || '8');
  const padY = parseFloat(bfEl.dataset.padY || '6');
  const originX = parseFloat(bfEl.dataset.originX || '0') || 0;

  const localX = clientX - rect.left - padX - cardW * 0.5;
  const localY = clientY - rect.top - padY - cardH * 0.5;

  const x = Math.max(0, Math.min(BOARD_LOGICAL_COLS - 0.85, localX / Math.max(1, unitW) + originX));
  const y = Math.max(0, Math.min(BOARD_LOGICAL_ROWS - 0.85, localY / Math.max(1, unitH)));
  return {
    x: Math.round(x * 100) / 100,
    y: Math.round(y * 100) / 100,
  };
}

let lastTapClickTime = 0;
let lastTapClickId = -1;

/**
 * Initiates a unified Pointer-Event drag gesture with clean click / double-click / drag separation.
 * Supports single & multi-select battlefield drag (`Move_positions`), hand reordering (`Reorder_hand`),
 * drag-up-to-cast (`Cast`), and drag to any zone pile (GY, Exile, Library, Command, Hand, Battlefield).
 */
export function startCardPointerGesture(params: StartCardDragParams): void {
  const {
    e,
    sourceKind,
    sourceSeat,
    obj,
    card,
    battlefieldObjects,
    handOrder,
    mySeat,
    sendCommand,
    onQuickClick,
    onDoubleClick,
  } = params;

  // Only primary mouse button / touch
  if (e.button !== 0) return;

  const startX = e.clientX;
  const startY = e.clientY;
  const targetEl = e.currentTarget as HTMLElement;
  const rect = targetEl.getBoundingClientRect();
  const grabOffsetX = startX - rect.left;
  const grabOffsetY = startY - rect.top;
  const pointerId = e.pointerId;
  const scrollingHand = sourceKind === 'hand' && targetEl.closest('.hand-arc-stage.is-scrollable');

  let dragging = false;
  let lastX = startX;
  let lastY = startY;
  let lastTs = performance.now();
  let vx = 0;
  let vy = 0;

  // Determine which object IDs move together if this turns into a drag
  const selected = tableStore.getSelectedIds();
  const isGroupDrag =
    sourceKind === 'battlefield' && selected.size > 1 && selected.has(obj.id);
  const objectIds = isGroupDrag ? Array.from(selected) : [obj.id];

  const isLegacy = battlefieldObjects ? detectLegacyPercentCoords(battlefieldObjects) : false;
  const initialPositions: Record<number, Position> = {};
  if (sourceKind === 'battlefield' && battlefieldObjects) {
    const optMap = tableStore.getOptimisticMap();
    for (const id of objectIds) {
      const found = battlefieldObjects.find((o) => o.id === id);
      if (found) {
        const opt = optMap.get(id);
        initialPositions[id] = opt ? opt.pos : normalizeBoardPosition(found.position, isLegacy);
      }
    }
  }

  const cleanup = () => {
    window.removeEventListener('pointermove', onMove);
    window.removeEventListener('pointerup', onUp);
    window.removeEventListener('pointercancel', onCancel);
    window.removeEventListener('blur', onCancel);
    window.removeEventListener('keydown', onKeyDown);
    try {
      if (targetEl.hasPointerCapture(pointerId)) {
        targetEl.releasePointerCapture(pointerId);
      }
    } catch {
      // ignore if detached
    }
  };

  const computeHandReorderIndex = (clientX: number, handEl: HTMLElement): number | null => {
    if (!handOrder || handOrder.length <= 1) return null;
    if (scrollingHand) {
      const slots = scrollingHand.querySelectorAll<HTMLElement>('.hand-arc-slot');
      const first = slots[0]?.getBoundingClientRect();
      const second = slots[1]?.getBoundingClientRect();
      if (first && second && second.left > first.left) {
        const index = Math.round((clientX - first.left - first.width / 2) / (second.left - first.left));
        return Math.max(0, Math.min(slots.length - 1, index));
      }
    }
    const hr = handEl.getBoundingClientRect();
    const rel = Math.max(0, Math.min(1, (clientX - hr.left) / Math.max(1, hr.width)));
    return Math.min(handOrder.length - 1, Math.floor(rel * handOrder.length));
  };

  const onMove = (ev: PointerEvent) => {
    const dx = ev.clientX - startX;
    const dy = ev.clientY - startY;

    if (!dragging) {
      if (Math.hypot(dx, dy) < DRAG_THRESHOLD_PX) return;
      if (mySeat === null) return; // Spectators cannot drag
      if (scrollingHand && e.pointerType !== 'mouse' && Math.abs(dx) > Math.abs(dy)) {
        // Native horizontal panning owns this gesture. A vertical lift still starts a drag.
        cleanup();
        return;
      }
      dragging = true;
      tableStore.setHovered(null);
      sfx.pickup();
      try {
        targetEl.setPointerCapture(pointerId);
      } catch {
        // ignore
      }
      const session: DragSession = {
        sourceKind,
        sourceSeat,
        primaryObjectId: obj.id,
        objectIds,
        initialPositions,
        grabOffsetX,
        grabOffsetY,
        clientX: ev.clientX,
        clientY: ev.clientY,
        vx: 0,
        vy: 0,
        activeDropZone: null,
        handReorderIndex: null,
        card,
        activeFace: obj.active_face,
        faceDown: obj.face_down,
      };
      tableStore.setDrag(session);
    }

    const now = performance.now();
    const dt = Math.max(8, now - lastTs);
    const instVx = ((ev.clientX - lastX) / dt) * 16;
    const instVy = ((ev.clientY - lastY) / dt) * 16;
    vx = vx * 0.55 + instVx * 0.45;
    vy = vy * 0.55 + instVy * 0.45;
    lastX = ev.clientX;
    lastY = ev.clientY;
    lastTs = now;

    const hit = findDropZoneAt(ev.clientX, ev.clientY);
    let activeDropZone = hit?.zone ?? null;
    let handReorderIndex: number | null = null;

    if (sourceKind === 'hand') {
      if (hit && hit.zone === `hand:${sourceSeat}`) {
        handReorderIndex = computeHandReorderIndex(ev.clientX, hit.el);
      } else if (!hit && startY - ev.clientY > 110 && !card?.is_land) {
        // Dragging a spell sharply upward out of hand highlights stack cast
        activeDropZone = 'stack';
      }
    }

    tableStore.updateDrag({
      clientX: ev.clientX,
      clientY: ev.clientY,
      vx,
      vy,
      activeDropZone,
      handReorderIndex,
    });
  };

  const onUp = (ev: PointerEvent) => {
    cleanup();

    if (!dragging) {
      // Clean click vs double-click handling
      const now = performance.now();
      const isDouble = lastTapClickId === obj.id && now - lastTapClickTime < 310 && !ev.shiftKey;
      lastTapClickId = obj.id;
      lastTapClickTime = now;

      if (isDouble && onDoubleClick) {
        lastTapClickId = -1;
        onDoubleClick();
      } else if (onQuickClick) {
        onQuickClick(ev);
      }
      return;
    }

    const drag = tableStore.getDrag();
    tableStore.setDrag(null);
    if (!drag || mySeat === null) return;

    const hit = findDropZoneAt(ev.clientX, ev.clientY);
    const dropZone = hit?.zone ?? drag.activeDropZone;

    if (!dropZone) {
      sfx.drop();
      return;
    }

    // 1. Hand reorder
    if (sourceKind === 'hand' && dropZone === `hand:${sourceSeat}` && handOrder && hit) {
      const targetIdx = computeHandReorderIndex(ev.clientX, hit.el);
      const fromIdx = handOrder.indexOf(obj.id);
      if (targetIdx !== null && fromIdx >= 0 && targetIdx !== fromIdx) {
        const nextOrder = [...handOrder];
        nextOrder.splice(fromIdx, 1);
        nextOrder.splice(targetIdx, 0, obj.id);
        sendCommand(cmd.reorderHand(nextOrder));
        sfx.drop();
      }
      return;
    }

    // 2. Stack drop -> Cast
    if (dropZone === 'stack') {
      if (objectIds.length === 1) {
        sendCommand(cmd.cast(obj.id));
        sfx.cast();
      }
      return;
    }

    // 3. Battlefield drop
    if (dropZone.startsWith('battlefield:') && hit) {
      const targetSeat = parseInt(dropZone.split(':')[1], 10);
      if (Number.isNaN(targetSeat)) return;
      const targetPos = clientToLogicalBoardPos(hit.el, ev.clientX, ev.clientY);

      if (sourceKind === 'battlefield' && targetSeat === sourceSeat) {
        if (objectIds.length > 1) {
          const anchorStart = initialPositions[obj.id] ?? targetPos;
          const deltaX = targetPos.x - anchorStart.x;
          const deltaY = targetPos.y - anchorStart.y;
          const moves: Array<[number, Position]> = objectIds.map((id) => {
            const p = initialPositions[id] ?? anchorStart;
            return [
              id,
              {
                x: Math.round(Math.max(0, Math.min(BOARD_LOGICAL_COLS - 0.85, p.x + deltaX)) * 100) / 100,
                y: Math.round(Math.max(0, Math.min(BOARD_LOGICAL_ROWS - 0.85, p.y + deltaY)) * 100) / 100,
              },
            ];
          });
          const seq = sendCommand(cmd.movePositions(moves));
          tableStore.setOptimisticPositions(moves, seq);
        } else {
          const seq = sendCommand(cmd.movePosition(obj.id, targetPos));
          tableStore.setOptimisticPositions([[obj.id, targetPos]], seq);
        }
        sfx.drop();
      } else {
        // Moving from Hand / Command / another player's Battlefield onto this Battlefield
        const faceDownArg =
          sourceKind === 'battlefield'
            ? null
            : sourceKind === 'hand' && !card?.is_land && ev.shiftKey
              ? true
              : false;
        const anchorStart = initialPositions[obj.id] ?? targetPos;
        const deltaX = targetPos.x - anchorStart.x;
        const deltaY = targetPos.y - anchorStart.y;
        for (const id of objectIds) {
          const destPos: Position =
            sourceKind === 'battlefield' && objectIds.length > 1 && initialPositions[id]
              ? {
                  x:
                    Math.round(
                      Math.max(0, Math.min(BOARD_LOGICAL_COLS - 0.85, initialPositions[id].x + deltaX)) * 100,
                    ) / 100,
                  y:
                    Math.round(
                      Math.max(0, Math.min(BOARD_LOGICAL_ROWS - 0.85, initialPositions[id].y + deltaY)) * 100,
                    ) / 100,
                }
              : targetPos;
          const seq = sendCommand(
            cmd.moveObject(id, ['Battlefield', { seat: targetSeat, position: destPos }], faceDownArg),
          );
          if (faceDownArg !== true) {
            tableStore.setOptimisticPositions([[id, destPos]], seq);
          }
        }
        sfx.drop();
      }
      return;
    }

    // 4. Other zone piles (hand, graveyard, exile, command, library)
    const [kind, seatStr] = dropZone.split(':');
    const targetSeat = parseInt(seatStr ?? '', 10);
    if (Number.isNaN(targetSeat)) return;

    for (const id of objectIds) {
      if (kind === 'hand') {
        sendCommand(cmd.moveObject(id, ['Hand', targetSeat]));
      } else if (kind === 'graveyard') {
        sendCommand(cmd.moveObject(id, ['Graveyard', targetSeat]));
      } else if (kind === 'exile') {
        sendCommand(cmd.moveObject(id, ['Exile', targetSeat]));
      } else if (kind === 'command') {
        sendCommand(cmd.moveObject(id, ['Command', targetSeat]));
      } else if (kind === 'library') {
        sendCommand(cmd.moveObject(id, ['Library_top', targetSeat]));
      }
    }
    sfx.drop();
  };

  const onCancel = () => {
    cleanup();
    if (dragging) {
      dragging = false;
      tableStore.setDrag(null);
    }
  };

  const onKeyDown = (ev: KeyboardEvent) => {
    if (ev.key === 'Escape') {
      onCancel();
    }
  };

  window.addEventListener('pointermove', onMove);
  window.addEventListener('pointerup', onUp);
  window.addEventListener('pointercancel', onCancel);
  window.addEventListener('blur', onCancel);
  window.addEventListener('keydown', onKeyDown);
}
