import { useSyncExternalStore } from 'react';
import {
  CardRef,
  Position,
  Seat,
  ServerViewPayload,
  TableEvent,
  TableView,
  Viewer,
  VisibleLogEntry,
  VisibleObject,
  viewerSeat,
} from '../protocol';

export type AtelierTheme = 'nocturnal' | 'paper';
export type TableLayoutMode = 'auto' | 'pod' | 'row' | 'carousel';

const THEME_STORAGE_KEY = 'quadrille-table:theme';
const LAYOUT_STORAGE_KEY = 'quadrille-table:layout';

function readInitialTheme(): AtelierTheme {
  try {
    if (typeof window !== 'undefined' && window.localStorage) {
      const saved = window.localStorage.getItem(THEME_STORAGE_KEY);
      if (saved === 'paper' || saved === 'nocturnal') {
        return saved;
      }
    }
  } catch {
    // ignore storage errors
  }
  return 'nocturnal';
}

function readInitialLayoutMode(): TableLayoutMode {
  try {
    if (typeof window !== 'undefined' && window.localStorage) {
      const saved = window.localStorage.getItem(LAYOUT_STORAGE_KEY);
      if (saved === 'auto' || saved === 'pod' || saved === 'row' || saved === 'carousel') {
        return saved;
      }
    }
  } catch {
    // ignore storage errors
  }
  return 'auto';
}

function readInitialChatDrawerOpen(): boolean {
  if (typeof window !== 'undefined' && window.innerWidth <= 900) {
    return false;
  }
  return true;
}

function syncDocumentTheme(theme: AtelierTheme): void {
  if (typeof document !== 'undefined' && document.documentElement) {
    document.documentElement.dataset.theme = theme;
  }
}

export interface HoverState {
  card: CardRef;
  activeFace: number;
  obj?: VisibleObject;
  anchorX?: number;
  modalRect?: { left: number; right: number; top: number; bottom: number };
}

export interface OptimisticPosEntry {
  pos: Position;
  seq: number;
  createdAt: number;
}

export interface LifePopup {
  id: number;
  seat: Seat;
  delta: number;
  createdAt: number;
}

export interface DragSession {
  sourceKind: 'battlefield' | 'hand' | 'command';
  sourceSeat: Seat;
  primaryObjectId: number;
  objectIds: number[];
  /** Logical starting positions for battlefield multi-card drag */
  initialPositions: Record<number, Position>;
  /** Anchor offset from pointer to card top-left (in px) */
  grabOffsetX: number;
  grabOffsetY: number;
  /** Current pointer viewport coordinates */
  clientX: number;
  clientY: number;
  /** Velocity for 2.5D tilt */
  vx: number;
  vy: number;
  /** Active drop zone identifier (e.g. 'battlefield:0', 'stack', 'graveyard:0', 'hand:0') */
  activeDropZone: string | null;
  /** Preview index when reordering hand */
  handReorderIndex: number | null;
  /** Primary card metadata for drag ghost rendering */
  card: CardRef | null;
  activeFace: number;
  faceDown: boolean;
}

export interface DragMeta {
  sourceKind: 'battlefield' | 'hand' | 'command';
  sourceSeat: Seat;
  primaryObjectId: number;
  objectIds: readonly number[];
  objectIdSet: ReadonlySet<number>;
  activeDropZone: string | null;
  handReorderIndex: number | null;
}

type Channel =
  | 'view'
  | 'log'
  | 'hover'
  | 'selection'
  | 'optimistic'
  | 'dragPos'
  | 'dragMeta'
  | 'popups'
  | 'ui';
type EventListener = (events: TableEvent[], view: TableView | null, mySeat: Seat | null) => void;

const EMPTY_SET: ReadonlySet<number> = new Set();

class TableStore {
  // Core server-synced state
  private _viewer: Viewer | null = null;
  private _view: TableView | null = null;
  private _version = 0;
  private _canUndo = false;
  private _cardCatalog = new Map<number, CardRef>();
  private _logEntries: VisibleLogEntry[] = [];
  private _logById = new Map<number, VisibleLogEntry>();

  // Client-only interactive state (separated by channel to eliminate cascading re-renders)
  private _hovered: HoverState | null = null;
  private _selectedIds = new Set<number>();
  private _optimistic = new Map<number, OptimisticPosEntry>();
  private _drag: DragSession | null = null;
  private _dragMeta: DragMeta | null = null;
  private _lifePopups: LifePopup[] = [];
  private _nextPopupId = 1;

  // UI density / preferences
  private _focusedOpponentSeat: Seat | null = null;
  private _carouselOpponentSeat: Seat | null = null;
  private _autoStackIdentical = true;
  private _expandedStacks = new Set<string>();
  private _chatDrawerOpen = readInitialChatDrawerOpen();
  private _stressMode = false;
  private _theme: AtelierTheme = readInitialTheme();
  private _layoutMode: TableLayoutMode = readInitialLayoutMode();

  constructor() {
    syncDocumentTheme(this._theme);
  }

  // Snapshot versions per channel for useSyncExternalStore referential stability
  private _viewSnap: {
    viewer: Viewer | null;
    view: TableView | null;
    version: number;
    canUndo: boolean;
    catalog: ReadonlyMap<number, CardRef>;
  } = {
    viewer: null,
    view: null,
    version: 0,
    canUndo: false,
    catalog: this._cardCatalog,
  };

  private _uiSnap: {
    focusedOpponentSeat: Seat | null;
    carouselOpponentSeat: Seat | null;
    autoStackIdentical: boolean;
    expandedStacks: ReadonlySet<string>;
    chatDrawerOpen: boolean;
    stressMode: boolean;
    theme: AtelierTheme;
    layoutMode: TableLayoutMode;
  } = {
    focusedOpponentSeat: null,
    carouselOpponentSeat: null,
    autoStackIdentical: true,
    expandedStacks: this._expandedStacks,
    chatDrawerOpen: this._chatDrawerOpen,
    stressMode: false,
    theme: this._theme,
    layoutMode: this._layoutMode,
  };

  private _selectedSnap: ReadonlySet<number> = EMPTY_SET;
  private _optimisticSnap: ReadonlyMap<number, OptimisticPosEntry> = new Map();

  private _listeners: Record<Channel, Set<() => void>> = {
    view: new Set(),
    log: new Set(),
    hover: new Set(),
    selection: new Set(),
    optimistic: new Set(),
    dragPos: new Set(),
    dragMeta: new Set(),
    popups: new Set(),
    ui: new Set(),
  };

  private _eventListeners = new Set<EventListener>();

  subscribe = (channel: Channel, cb: () => void): (() => void) => {
    this._listeners[channel].add(cb);
    return () => {
      this._listeners[channel].delete(cb);
    };
  };

  onTableEvents = (cb: EventListener): (() => void) => {
    this._eventListeners.add(cb);
    return () => {
      this._eventListeners.delete(cb);
    };
  };

  private emit(channel: Channel): void {
    this._listeners[channel].forEach((cb) => cb());
  }

  // ---- Getters ----
  getViewSnap = () => this._viewSnap;
  getLogEntries = () => this._logEntries;
  getHovered = () => this._hovered;
  getSelectedIds = () => this._selectedSnap;
  getOptimisticMap = () => this._optimisticSnap;
  getDrag = () => this._drag;
  getDragMeta = () => this._dragMeta;
  getLifePopups = () => this._lifePopups;
  getUiSnap = () => this._uiSnap;

  getCardById(cardId: number | null | undefined): CardRef | null {
    if (cardId === null || cardId === undefined) return null;
    return this._cardCatalog.get(cardId) ?? null;
  }

  resolveObjectCard(obj: VisibleObject | null | undefined): CardRef | null {
    if (!obj) return null;
    if (obj.card) return obj.card;
    if (obj.card_id !== undefined && obj.card_id !== null) {
      return this._cardCatalog.get(obj.card_id) ?? null;
    }
    return null;
  }

  // ---- Mutations ----
  setViewer(viewer: Viewer | null): void {
    this._viewer = viewer;
    this._viewSnap = { ...this._viewSnap, viewer };
    this.emit('view');
  }

  resetSession(): void {
    this._viewer = null;
    this._view = null;
    this._version = 0;
    this._canUndo = false;
    this._cardCatalog = new Map();
    this._logEntries = [];
    this._logById.clear();
    this._hovered = null;
    this._selectedIds = new Set();
    this._selectedSnap = EMPTY_SET;
    this._optimistic = new Map();
    this._optimisticSnap = new Map();
    this._drag = null;
    this._dragMeta = null;
    this._lifePopups = [];
    this._focusedOpponentSeat = null;
    this._viewSnap = {
      viewer: null,
      view: null,
      version: 0,
      canUndo: false,
      catalog: this._cardCatalog,
    };
    this._uiSnap = {
      ...this._uiSnap,
      focusedOpponentSeat: null,
    };
    this.emit('view');
    this.emit('log');
    this.emit('hover');
    this.emit('selection');
    this.emit('optimistic');
    this.emit('dragPos');
    this.emit('dragMeta');
    this.emit('popups');
    this.emit('ui');
  }

  applyServerView(payload: ServerViewPayload): void {
    const prevView = this._view;
    const prevLifeBySeat = new Map<Seat, number>();
    if (prevView) {
      for (const p of prevView.players) {
        prevLifeBySeat.set(p.seat, p.life);
      }
    }
    const prevPriority = prevView?.priority ?? null;

    // 1. Update card catalog (clone Map on change so useSyncExternalStore snapshots stay immutable)
    let nextCatalog = payload.catalog_reset ? new Map<number, CardRef>() : this._cardCatalog;
    let catalogCloned = Boolean(payload.catalog_reset);
    const setCatalogEntry = (id: number, card: CardRef) => {
      if (!catalogCloned) {
        nextCatalog = new Map(this._cardCatalog);
        catalogCloned = true;
      }
      nextCatalog.set(id, card);
    };
    if (payload.card_catalog && payload.card_catalog.length > 0) {
      for (const entry of payload.card_catalog) {
        setCatalogEntry(entry.card_id, entry.card);
      }
    }
    // Also index any inline cards with card_id so catalog stays warm
    const indexObj = (o: VisibleObject) => {
      if (o.card && o.card_id !== undefined && o.card_id !== null) {
        setCatalogEntry(o.card_id, o.card);
      }
    };
    for (const p of payload.view.players) {
      p.hand.forEach(indexObj);
      p.battlefield.forEach(indexObj);
      p.graveyard.forEach(indexObj);
      p.exile.forEach(indexObj);
      p.command.forEach(indexObj);
    }
    for (const st of payload.view.stack) {
      if (st.card && st.card_id !== undefined && st.card_id !== null) {
        setCatalogEntry(st.card_id, st.card);
      }
    }
    this._cardCatalog = nextCatalog;

    // 2. Update core view snapshot
    this._version = payload.version;
    this._canUndo = payload.can_undo;
    this._view = payload.view;
    if (!this._viewer) {
      this._viewer = payload.view.viewer;
    }
    this._viewSnap = {
      viewer: this._viewer,
      view: this._view,
      version: this._version,
      canUndo: this._canUndo,
      catalog: this._cardCatalog,
    };

    // 3. Clear optimistic positions on catalog_reset (reconnect/initial sync) or when ack_seq >= entry.seq
    if (this._optimistic.size > 0) {
      if (payload.catalog_reset) {
        this._optimistic = new Map();
        this._optimisticSnap = new Map();
        this.emit('optimistic');
      } else {
        const ack = payload.ack_seq;
        const now = performance.now();
        let changed = false;
        const nextOpt = new Map(this._optimistic);
        for (const [oid, entry] of nextOpt.entries()) {
          if (ack !== undefined && ack !== null) {
            if (ack >= entry.seq) {
              nextOpt.delete(oid);
              changed = true;
            }
          } else if (now - entry.createdAt > 1800) {
            // Legacy server fallback without ack_seq
            nextOpt.delete(oid);
            changed = true;
          }
        }
        if (changed) {
          this._optimistic = nextOpt;
          this._optimisticSnap = new Map(nextOpt);
          this.emit('optimistic');
        }
      }
    }

    // 4. Prune selectedIds that are no longer on any battlefield
    if (this._selectedIds.size > 0) {
      const validIds = new Set<number>();
      for (const p of payload.view.players) {
        for (const o of p.battlefield) validIds.add(o.id);
      }
      let selChanged = false;
      for (const id of Array.from(this._selectedIds)) {
        if (!validIds.has(id)) {
          this._selectedIds.delete(id);
          selChanged = true;
        }
      }
      if (selChanged) {
        this._selectedSnap = new Set(this._selectedIds);
        this.emit('selection');
      }
    }

    // 5. Update logs (incremental or full reset)
    this.mergeLogs(payload.log, Boolean(payload.log_reset));

    // 6. Synthesize fallback events if server didn't send events[]
    const events: TableEvent[] = payload.events ? [...payload.events] : [];
    const hasExplicitLife = events.some((e) => e[0] === 'Life_changed');
    if (!hasExplicitLife && prevView) {
      for (const p of payload.view.players) {
        const oldLife = prevLifeBySeat.get(p.seat);
        if (oldLife !== undefined && oldLife !== p.life) {
          events.push(['Life_changed', { seat: p.seat, old_life: oldLife, new_life: p.life, delta: p.life - oldLife }]);
        }
      }
    }
    const hasExplicitPrio = events.some((e) => e[0] === 'Priority_changed');
    if (!hasExplicitPrio && prevView && prevPriority !== payload.view.priority) {
      events.push(['Priority_changed', { priority: payload.view.priority }]);
    }

    // Trigger life popups for Life_changed events
    for (const ev of events) {
      if (ev[0] === 'Life_changed') {
        const data = ev[1];
        const delta =
          data.delta !== undefined
            ? data.delta
            : data.new_life !== undefined && data.old_life !== undefined
              ? data.new_life - data.old_life
              : 0;
        if (delta !== 0) {
          this.pushLifePopup(data.seat, delta);
        }
      }
    }

    this.emit('view');

    if (events.length > 0) {
      const mySeat = this._viewer ? viewerSeat(this._viewer) : null;
      this._eventListeners.forEach((cb) => cb(events, this._view, mySeat));
    }
  }

  mergeLogs(entries: VisibleLogEntry[], reset: boolean): void {
    if (!entries) return;
    if (reset || this._logEntries.length === 0) {
      this._logById.clear();
      for (const e of entries) this._logById.set(e.id, e);
      this._logEntries = [...entries];
      this.emit('log');
      return;
    }
    // If the payload starts from an older or identical first id with full array, replace cleanly
    if (entries.length > 0 && entries[0].id <= this._logEntries[0].id && entries.length >= this._logEntries.length) {
      this._logById.clear();
      for (const e of entries) this._logById.set(e.id, e);
      this._logEntries = [...entries];
      this.emit('log');
      return;
    }
    let added = false;
    for (const e of entries) {
      if (!this._logById.has(e.id)) {
        this._logById.set(e.id, e);
        this._logEntries.push(e);
        added = true;
      }
    }
    if (added) {
      if (this._logEntries.length > 400) {
        this._logEntries = this._logEntries.slice(-400);
      } else {
        this._logEntries = [...this._logEntries];
      }
      this.emit('log');
    }
  }

  // ---- Hover (isolated channel!) ----
  setHovered(h: HoverState | null): void {
    if (this._hovered === h) return;
    if (
      this._hovered &&
      h &&
      this._hovered.card === h.card &&
      this._hovered.activeFace === h.activeFace &&
      this._hovered.obj?.id === h.obj?.id
    ) {
      return;
    }
    this._hovered = h;
    this.emit('hover');
  }

  // ---- Selection ----
  selectOnly(id: number | null): void {
    if (id === null) {
      if (this._selectedIds.size === 0) return;
      this._selectedIds.clear();
    } else {
      if (this._selectedIds.size === 1 && this._selectedIds.has(id)) return;
      this._selectedIds = new Set([id]);
    }
    this._selectedSnap = new Set(this._selectedIds);
    this.emit('selection');
  }

  toggleSelected(id: number): void {
    if (this._selectedIds.has(id)) {
      this._selectedIds.delete(id);
    } else {
      this._selectedIds.add(id);
    }
    this._selectedSnap = new Set(this._selectedIds);
    this.emit('selection');
  }

  setSelectedMany(ids: number[]): void {
    this._selectedIds = new Set(ids);
    this._selectedSnap = new Set(this._selectedIds);
    this.emit('selection');
  }

  clearSelection(): void {
    if (this._selectedIds.size === 0) return;
    this._selectedIds.clear();
    this._selectedSnap = EMPTY_SET;
    this.emit('selection');
  }

  // ---- Optimistic positions ----
  setOptimisticPositions(moves: Array<[number, Position]>, seq: number): void {
    const now = performance.now();
    const next = new Map(this._optimistic);
    for (const [id, pos] of moves) {
      next.set(id, { pos, seq, createdAt: now });
    }
    this._optimistic = next;
    this._optimisticSnap = new Map(next);
    this.emit('optimistic');
  }

  clearOptimisticPosition(id: number): void {
    if (!this._optimistic.has(id)) return;
    const next = new Map(this._optimistic);
    next.delete(id);
    this._optimistic = next;
    this._optimisticSnap = new Map(next);
    this.emit('optimistic');
  }

  clearOptimisticUpToSeq(seq: number): void {
    if (this._optimistic.size === 0) return;
    let changed = false;
    const next = new Map(this._optimistic);
    for (const [oid, entry] of next.entries()) {
      if (entry.seq <= seq) {
        next.delete(oid);
        changed = true;
      }
    }
    if (changed) {
      this._optimistic = next;
      this._optimisticSnap = new Map(next);
      this.emit('optimistic');
    }
  }

  clearAllOptimistic(): void {
    if (this._optimistic.size === 0) return;
    this._optimistic = new Map();
    this._optimisticSnap = new Map();
    this.emit('optimistic');
  }

  // ---- Pointer Drag Session (split into high-freq dragPos & low-freq dragMeta) ----
  setDrag(session: DragSession | null): void {
    this._drag = session;
    this._dragMeta = session
      ? {
          sourceKind: session.sourceKind,
          sourceSeat: session.sourceSeat,
          primaryObjectId: session.primaryObjectId,
          objectIds: session.objectIds,
          objectIdSet: new Set(session.objectIds),
          activeDropZone: session.activeDropZone,
          handReorderIndex: session.handReorderIndex,
        }
      : null;
    this.emit('dragPos');
    this.emit('dragMeta');
  }

  updateDrag(patch: Partial<DragSession>): void {
    if (!this._drag) return;
    const prevZone = this._drag.activeDropZone;
    const prevReorder = this._drag.handReorderIndex;
    this._drag = { ...this._drag, ...patch };
    this.emit('dragPos');
    if (
      this._dragMeta &&
      (this._drag.activeDropZone !== prevZone || this._drag.handReorderIndex !== prevReorder)
    ) {
      this._dragMeta = {
        ...this._dragMeta,
        activeDropZone: this._drag.activeDropZone,
        handReorderIndex: this._drag.handReorderIndex,
      };
      this.emit('dragMeta');
    }
  }

  // ---- Floating Life Popups ----
  pushLifePopup(seat: Seat, delta: number): void {
    const id = this._nextPopupId++;
    const popup: LifePopup = { id, seat, delta, createdAt: performance.now() };
    this._lifePopups = [...this._lifePopups, popup];
    this.emit('popups');
    window.setTimeout(() => {
      this._lifePopups = this._lifePopups.filter((p) => p.id !== id);
      this.emit('popups');
    }, 1050);
  }

  // ---- UI Density Controls ----
  setFocusedOpponent(seat: Seat | null): void {
    if (this._focusedOpponentSeat === seat) return;
    this._focusedOpponentSeat = seat;
    this._uiSnap = { ...this._uiSnap, focusedOpponentSeat: seat };
    this.emit('ui');
  }

  setAutoStackIdentical(enabled: boolean): void {
    if (this._autoStackIdentical === enabled) return;
    this._autoStackIdentical = enabled;
    this._uiSnap = { ...this._uiSnap, autoStackIdentical: enabled };
    this.emit('ui');
  }

  toggleStackExpanded(groupKey: string): void {
    const next = new Set(this._expandedStacks);
    if (next.has(groupKey)) next.delete(groupKey);
    else next.add(groupKey);
    this._expandedStacks = next;
    this._uiSnap = { ...this._uiSnap, expandedStacks: next };
    this.emit('ui');
  }

  setChatDrawerOpen(open: boolean): void {
    if (this._chatDrawerOpen === open) return;
    this._chatDrawerOpen = open;
    this._uiSnap = { ...this._uiSnap, chatDrawerOpen: open };
    this.emit('ui');
  }

  setStressMode(on: boolean): void {
    if (this._stressMode === on) return;
    this._stressMode = on;
    this._uiSnap = { ...this._uiSnap, stressMode: on };
    this.emit('ui');
  }

  setTheme(theme: AtelierTheme): void {
    if (this._theme === theme) return;
    this._theme = theme;
    try {
      if (typeof window !== 'undefined' && window.localStorage) {
        window.localStorage.setItem(THEME_STORAGE_KEY, theme);
      }
    } catch {
      // ignore storage errors
    }
    syncDocumentTheme(theme);
    this._uiSnap = { ...this._uiSnap, theme };
    this.emit('ui');
  }

  setLayoutMode(layoutMode: TableLayoutMode): void {
    if (this._layoutMode === layoutMode) return;
    this._layoutMode = layoutMode;
    try {
      if (typeof window !== 'undefined' && window.localStorage) {
        window.localStorage.setItem(LAYOUT_STORAGE_KEY, layoutMode);
      }
    } catch {
      // ignore storage errors
    }
    this._uiSnap = { ...this._uiSnap, layoutMode };
    this.emit('ui');
  }

  setCarouselOpponentSeat(seat: Seat | null): void {
    if (this._carouselOpponentSeat === seat) return;
    this._carouselOpponentSeat = seat;
    this._uiSnap = { ...this._uiSnap, carouselOpponentSeat: seat };
    this.emit('ui');
  }

  toggleTheme(): void {
    this.setTheme(this._theme === 'nocturnal' ? 'paper' : 'nocturnal');
  }

  emitSyntheticEvents(events: TableEvent[]): void {
    const mySeat = this._viewer ? viewerSeat(this._viewer) : null;
    this._eventListeners.forEach((cb) => cb(events, this._view, mySeat));
  }
}

export const tableStore = new TableStore();

// ---- React Hooks ----
export function useTableView() {
  return useSyncExternalStore(
    (cb) => tableStore.subscribe('view', cb),
    tableStore.getViewSnap,
  );
}

export function useLogEntries() {
  return useSyncExternalStore(
    (cb) => tableStore.subscribe('log', cb),
    tableStore.getLogEntries,
  );
}

export function useHoveredCard() {
  return useSyncExternalStore(
    (cb) => tableStore.subscribe('hover', cb),
    tableStore.getHovered,
  );
}

export function useSelectedIds() {
  return useSyncExternalStore(
    (cb) => tableStore.subscribe('selection', cb),
    tableStore.getSelectedIds,
  );
}

export function useOptimisticPositions() {
  return useSyncExternalStore(
    (cb) => tableStore.subscribe('optimistic', cb),
    tableStore.getOptimisticMap,
  );
}

export function useDragSession() {
  return useSyncExternalStore(
    (cb) => tableStore.subscribe('dragPos', cb),
    tableStore.getDrag,
  );
}

export function useDragMeta() {
  return useSyncExternalStore(
    (cb) => tableStore.subscribe('dragMeta', cb),
    tableStore.getDragMeta,
  );
}

export function useLifePopups() {
  return useSyncExternalStore(
    (cb) => tableStore.subscribe('popups', cb),
    tableStore.getLifePopups,
  );
}

export function useTableUi() {
  return useSyncExternalStore(
    (cb) => tableStore.subscribe('ui', cb),
    tableStore.getUiSnap,
  );
}
