import React, { useCallback, useEffect, useRef, useState } from 'react';
import {
  ArrowSource,
  CardRef,
  ClientMsg,
  Command,
  Position,
  Seat,
  ServerMsg,
  TableView,
  Viewer,
  VisibleLogEntry,
  VisibleObject,
  cmd,
  viewerSeat,
} from './protocol';
import { CardTile } from './components/CardTile';
import { CardZoom } from './components/CardZoom';
import { ContextMenu, ContextMenuTarget } from './components/ContextMenu';
import {
  CheatSheetModal,
  DeckImportModal,
  LibraryViewerModal,
  PileViewerModal,
  PlayerDetailsModal,
  StackPlaceholderModal,
  TokenCreatorModal,
} from './components/Modals';
import { PlayerArea } from './components/PlayerArea';
import { TargetArrows } from './components/TargetArrows';
import { TurnSkeletonBar } from './components/TurnSkeletonBar';

function randomRoomCode(): string {
  const words = ['lotus', 'mox', 'mana', 'guild', 'spire', 'grove', 'vault', 'spark'];
  const w = words[Math.floor(Math.random() * words.length)];
  const n = Math.floor(100 + Math.random() * 900);
  return `${w}-${n}`;
}

function getQueryRoom(): string {
  const params = new URLSearchParams(window.location.search);
  return params.get('room') ?? '';
}

function tokenStorageKey(room: string): string {
  return `quadrille-table:token:${room.toLowerCase()}`;
}

export const App: React.FC = () => {
  const initialRoom = getQueryRoom();
  const [roomInput, setRoomInput] = useState(initialRoom || randomRoomCode());
  const [nameInput, setNameInput] = useState(() => localStorage.getItem('quadrille-table:name') ?? '');
  const [maxSeatsInput, setMaxSeatsInput] = useState(4);
  const [joinAsSpectator, setJoinAsSpectator] = useState(false);

  const [joinedRoom, setJoinedRoom] = useState<string | null>(null);
  const [connected, setConnected] = useState(false);
  const [viewer, setViewer] = useState<Viewer | null>(null);
  const [view, setView] = useState<TableView | null>(null);
  const [version, setVersion] = useState(0);
  const [canUndo, setCanUndo] = useState(false);
  const [logEntries, setLogEntries] = useState<VisibleLogEntry[]>([]);

  const [hovered, setHovered] = useState<{ card: CardRef; activeFace: number; obj?: VisibleObject } | null>(null);
  const [selectedObjectId, setSelectedObjectId] = useState<number | null>(null);
  const [optimisticPositions, setOptimisticPositions] = useState<Record<number, Position>>({});
  const [contextMenu, setContextMenu] = useState<{ x: number; y: number; target: ContextMenuTarget } | null>(null);

  const [showDeckImport, setShowDeckImport] = useState(false);
  const [importStatus, setImportStatus] = useState<{ loading: boolean; importedCards?: number; warnings?: string[] }>({
    loading: false,
  });
  const [showTokenCreator, setShowTokenCreator] = useState(false);
  const [showStackModal, setShowStackModal] = useState(false);
  const [showCheatSheet, setShowCheatSheet] = useState(false);
  const [openPile, setOpenPile] = useState<{ seat: Seat; pile: 'graveyard' | 'exile' | 'command' } | null>(null);
  const [detailsSeat, setDetailsSeat] = useState<Seat | null>(null);
  const [showLibraryModal, setShowLibraryModal] = useState(true);

  const [pendingAttachSource, setPendingAttachSource] = useState<number | null>(null);
  const [pendingArrow, setPendingArrow] = useState<{ source: ArrowSource; label: string } | null>(null);

  const [sideTab, setSideTab] = useState<'all' | 'actions' | 'chat'>('all');
  const [chatText, setChatText] = useState('');
  const [handDropHover, setHandDropHover] = useState(false);
  const [dismissedAlertsKey, setDismissedAlertsKey] = useState<string>('');
  const [toast, setToast] = useState<string | null>(null);

  const wsRef = useRef<WebSocket | null>(null);
  const seqRef = useRef(1);
  const logEndRef = useRef<HTMLDivElement | null>(null);
  const reconnectTimerRef = useRef<number | null>(null);

  const showToast = useCallback((msg: string) => {
    setToast(msg);
    window.setTimeout(() => {
      setToast((prev) => (prev === msg ? null : prev));
    }, 3800);
  }, []);

  const sendMsg = useCallback((msg: ClientMsg) => {
    const ws = wsRef.current;
    if (ws && ws.readyState === WebSocket.OPEN) {
      ws.send(JSON.stringify(msg));
    }
  }, []);

  const sendCommand = useCallback(
    (command: Command) => {
      const seq = seqRef.current++;
      sendMsg(['Command', { seq, command }]);
    },
    [sendMsg],
  );

  const connectToRoom = useCallback(
    (roomCode: string, displayName: string, maxSeats: number, asSpectator: boolean) => {
      const cleanRoom = roomCode.trim().toLowerCase() || randomRoomCode();
      const cleanName = displayName.trim() || 'Player';
      localStorage.setItem('quadrille-table:name', cleanName);

      const url = new URL(window.location.href);
      url.searchParams.set('room', cleanRoom);
      window.history.replaceState({}, '', url.toString());

      setJoinedRoom(cleanRoom);

      const openWs = () => {
        const proto = window.location.protocol === 'https:' ? 'wss:' : 'ws:';
        const ws = new WebSocket(`${proto}//${window.location.host}/ws`);
        wsRef.current = ws;

        ws.onopen = () => {
          setConnected(true);
          const storedToken = localStorage.getItem(tokenStorageKey(cleanRoom)) ?? undefined;
          const hello: ClientMsg = [
            'Hello',
            {
              room: cleanRoom,
              name: cleanName,
              token: asSpectator ? undefined : storedToken,
              max_seats: maxSeats,
              as_spectator: asSpectator || undefined,
            },
          ];
          ws.send(JSON.stringify(hello));
        };

        ws.onmessage = (ev) => {
          try {
            const msg = JSON.parse(ev.data) as ServerMsg;
            if (msg[0] === 'Welcome') {
              const w = msg[1];
              setViewer(w.viewer);
              if (w.token) {
                localStorage.setItem(tokenStorageKey(w.room), w.token);
              }
            } else if (msg[0] === 'View') {
              const v = msg[1];
              setVersion(v.version);
              setCanUndo(v.can_undo);
              setView(v.view);
              setLogEntries(v.log);
              setOptimisticPositions({});
              if (v.view.library_view) {
                setShowLibraryModal(true);
              }
            } else if (msg[0] === 'Import_result') {
              setImportStatus({
                loading: false,
                importedCards: msg[1].imported_cards,
                warnings: msg[1].warnings,
              });
              showToast(`Imported ${msg[1].imported_cards} cards.`);
            } else if (msg[0] === 'Error') {
              setImportStatus((prev) => (prev.loading ? { ...prev, loading: false } : prev));
              showToast(`Server: ${msg[1].message}`);
            }
          } catch {
            // ignore malformed frame
          }
        };

        ws.onclose = () => {
          setConnected(false);
          if (wsRef.current === ws) {
            reconnectTimerRef.current = window.setTimeout(() => {
              openWs();
            }, 1500);
          }
        };
      };

      if (wsRef.current) {
        const old = wsRef.current;
        wsRef.current = null;
        old.close();
      }
      if (reconnectTimerRef.current !== null) {
        clearTimeout(reconnectTimerRef.current);
      }
      openWs();
    },
    [showToast],
  );

  // Auto-rejoin if URL has ?room= and user already has a stored name+token
  useEffect(() => {
    if (initialRoom) {
      const savedToken = localStorage.getItem(tokenStorageKey(initialRoom));
      const savedName = localStorage.getItem('quadrille-table:name');
      if (savedToken && savedName) {
        connectToRoom(initialRoom, savedName, 4, false);
      }
    }
    return () => {
      if (reconnectTimerRef.current !== null) clearTimeout(reconnectTimerRef.current);
      if (wsRef.current) {
        const ws = wsRef.current;
        wsRef.current = null;
        ws.close();
      }
    };
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, []);

  useEffect(() => {
    logEndRef.current?.scrollIntoView({ behavior: 'smooth' });
  }, [logEntries.length]);

  const mySeat = viewer ? viewerSeat(viewer) : null;
  const selfPlayer = view && mySeat !== null ? view.players.find((p) => p.seat === mySeat) ?? null : null;
  const opponents = view
    ? view.players.filter((p) => (mySeat !== null ? p.seat !== mySeat : true))
    : [];

  // Keyboard shortcuts
  useEffect(() => {
    if (!joinedRoom || !view) return;
    const onKeyDown = (e: KeyboardEvent) => {
      const target = e.target as HTMLElement | null;
      if (
        target &&
        (target.tagName === 'INPUT' || target.tagName === 'TEXTAREA' || target.tagName === 'SELECT')
      ) {
        return;
      }
      if (e.key === '?' || (e.shiftKey && e.key === '/')) {
        e.preventDefault();
        setShowCheatSheet((v) => !v);
        return;
      }
      if (e.key === 'Escape') {
        setPendingAttachSource(null);
        setPendingArrow(null);
        setContextMenu(null);
        return;
      }
      if (mySeat === null) return;

      if ((e.metaKey || e.ctrlKey) && e.key.toLowerCase() === 'z') {
        e.preventDefault();
        sendCommand(cmd.undo());
        return;
      }
      if (e.metaKey || e.ctrlKey || e.altKey) return;

      const k = e.key.toLowerCase();
      if (e.code === 'Space' || e.key === ' ') {
        e.preventDefault();
        sendCommand(cmd.passPriority());
      } else if (k === 'd') {
        e.preventDefault();
        sendCommand(cmd.draw(mySeat, 1));
      } else if (k === 'u') {
        e.preventDefault();
        sendCommand(cmd.untapAll(mySeat));
      } else if (k === 'z') {
        e.preventDefault();
        sendCommand(cmd.undo());
      } else if (k === 'n') {
        e.preventDefault();
        sendCommand(cmd.nextStep());
      } else if (k === 'e') {
        e.preventDefault();
        sendCommand(cmd.endTurn());
      } else if (k === 'h') {
        e.preventDefault();
        sendCommand(cmd.reopenPriority());
      } else if (k === 's') {
        e.preventDefault();
        sendCommand(cmd.shuffle(mySeat));
      } else if (k === 't') {
        const targetObj =
          hovered?.obj ??
          (selectedObjectId !== null
            ? view.players.flatMap((p) => p.battlefield).find((o) => o.id === selectedObjectId)
            : undefined);
        if (targetObj && targetObj.zone[0] === 'Battlefield') {
          e.preventDefault();
          sendCommand(targetObj.tapped ? cmd.untap(targetObj.id) : cmd.tap(targetObj.id));
        }
      }
    };
    window.addEventListener('keydown', onKeyDown);
    return () => window.removeEventListener('keydown', onKeyDown);
  }, [joinedRoom, view, mySeat, hovered, selectedObjectId, sendCommand]);

  const handleImportDeck = (decklist_text: string, shuffle_and_draw_opening: boolean) => {
    setImportStatus({ loading: true });
    const seq = seqRef.current++;
    sendMsg(['Import_deck', { seq, decklist_text, shuffle_and_draw_opening }]);
  };

  const handlePickTargetObject = (targetObjectId: number) => {
    if (pendingAttachSource !== null) {
      sendCommand(cmd.attach(pendingAttachSource, targetObjectId));
      setPendingAttachSource(null);
    } else if (pendingArrow !== null) {
      sendCommand(cmd.addTargetArrow(pendingArrow.source, ['Object', targetObjectId]));
      setPendingArrow(null);
    }
  };

  const handlePickTargetPlayer = (targetSeat: Seat) => {
    if (pendingArrow !== null) {
      sendCommand(cmd.addTargetArrow(pendingArrow.source, ['Player', targetSeat]));
      setPendingArrow(null);
    }
  };

  if (!joinedRoom) {
    return (
      <div className="lobby-wrap">
        <form
          className="lobby-card"
          onSubmit={(e) => {
            e.preventDefault();
            connectToRoom(roomInput, nameInput, maxSeatsInput, joinAsSpectator);
          }}
        >
          <h1>Quadrille Table</h1>
          <p className="lobby-sub">
            Browser-based virtual tabletop for Commander. Open a room link to join your table — no install required.
          </p>
          <div className="form-field">
            <label>Room Code</label>
            <input
              value={roomInput}
              onChange={(e) => setRoomInput(e.target.value)}
              placeholder="e.g. friday-night"
              required
            />
          </div>
          <div className="form-field">
            <label>Display Name</label>
            <input
              autoFocus
              value={nameInput}
              onChange={(e) => setNameInput(e.target.value)}
              placeholder="Your table name"
              required
            />
          </div>
          <div className="form-row" style={{ marginBottom: 16 }}>
            <div className="form-field" style={{ flex: 1, marginBottom: 0 }}>
              <label>Table Size (new rooms)</label>
              <select
                value={maxSeatsInput}
                onChange={(e) => setMaxSeatsInput(parseInt(e.target.value, 10))}
              >
                {[2, 3, 4, 5, 6].map((n) => (
                  <option key={n} value={n}>
                    {n} Players
                  </option>
                ))}
              </select>
            </div>
            <label style={{ display: 'flex', alignItems: 'center', gap: 6, marginTop: 16, cursor: 'pointer' }}>
              <input
                type="checkbox"
                checked={joinAsSpectator}
                onChange={(e) => setJoinAsSpectator(e.target.checked)}
              />
              Spectate
            </label>
          </div>
          <button type="submit" className="primary" style={{ width: '100%', padding: '10px 14px' }}>
            Join Table
          </button>
        </form>
      </div>
    );
  }

  const filteredLogs = logEntries.filter((entry) => {
    if (sideTab === 'all') return true;
    if (sideTab === 'chat') return entry.kind[0] === 'Chat';
    return entry.kind[0] !== 'Chat';
  });

  const pendingPickMode =
    pendingAttachSource !== null ? 'attach' : pendingArrow !== null ? 'arrow' : 'none';

  const openPilePlayer = openPile && view ? view.players.find((p) => p.seat === openPile.seat) ?? null : null;
  const openPileObjects = openPilePlayer
    ? openPile!.pile === 'graveyard'
      ? openPilePlayer.graveyard
      : openPile!.pile === 'exile'
        ? openPilePlayer.exile
        : openPilePlayer.command
    : [];

  const detailsPlayer =
    detailsSeat !== null && view ? view.players.find((p) => p.seat === detailsSeat) ?? null : null;

  return (
    <div className="table-shell">
      <div className="topbar">
        <div className="brand-pill">
          <span className={`status-dot ${connected ? 'connected' : 'disconnected'}`} />
          <span>Quadrille Table</span>
        </div>
        <span className="room-badge">Room: {joinedRoom}</span>
        <button
          onClick={() => {
            navigator.clipboard?.writeText(window.location.href);
            showToast('Invite link copied to clipboard!');
          }}
        >
          Copy Invite Link
        </button>

        {mySeat !== null && (
          <div className="topbar-group">
            <button className="primary" onClick={() => setShowDeckImport(true)}>
              Import Deck
            </button>
            <button onClick={() => setShowTokenCreator(true)}>+ Token</button>
            <button onClick={() => sendCommand(cmd.untapAll(mySeat))} title="Shortcut: U">
              Untap All
            </button>
            <button onClick={() => sendCommand(cmd.draw(mySeat, 1))} title="Shortcut: D">
              Draw
            </button>
            <button onClick={() => sendCommand(cmd.rollDie(20))}>Roll d20</button>
            <button onClick={() => sendCommand(cmd.flipCoin())}>Flip Coin</button>
            <button
              disabled={!canUndo}
              onClick={() => sendCommand(cmd.undo())}
              title="Shortcut: Z / Ctrl+Z"
            >
              Undo
            </button>
            {view && view.arrows.length > 0 && (
              <button onClick={() => sendCommand(cmd.clearArrows())}>Clear Arrows</button>
            )}
          </div>
        )}

        <div className="topbar-spacer" />

        <div className="topbar-group">
          {viewer && (
            <span className="room-badge">
              {viewer[0] === 'Spectator' ? 'Spectator' : `Seat ${viewer[1] + 1}`}
            </span>
          )}
          <button onClick={() => setShowCheatSheet(true)} title="Keyboard shortcuts (?)">
            ? Keys
          </button>
        </div>
      </div>

      {view && view.alerts.length > 0 && view.alerts.join('|') !== dismissedAlertsKey && (
        <div className="alert-banner">
          <span>
            <strong>Table Check (non-blocking):</strong> {view.alerts.join(' · ')}
          </span>
          <button onClick={() => setDismissedAlertsKey(view.alerts.join('|'))}>Dismiss</button>
        </div>
      )}

      {pendingPickMode !== 'none' && (
        <div className="mode-banner">
          <span>
            {pendingPickMode === 'attach'
              ? 'Click any permanent on the battlefield to attach to it.'
              : `Click any card or player header to draw a target arrow from "${pendingArrow?.label}".`}
          </span>
          <button
            onClick={() => {
              setPendingAttachSource(null);
              setPendingArrow(null);
            }}
          >
            Cancel (Esc)
          </button>
        </div>
      )}

      <div className="workspace">
        <div className="table-main">
          {!view ? (
            <div style={{ padding: 32, color: '#93a1b8' }}>Connecting to room {joinedRoom}…</div>
          ) : (
            <>
              {opponents.length > 0 && (
                <div className={`opponents-grid count-${Math.min(5, opponents.length)}`}>
                  {opponents.map((opp) => (
                    <PlayerArea
                      key={opp.seat}
                      player={opp}
                      isSelf={false}
                      isActiveTurn={view.active_player === opp.seat}
                      hasPriority={view.priority === opp.seat}
                      mySeat={mySeat}
                      selectedObjectId={selectedObjectId}
                      optimisticPositions={optimisticPositions}
                      pendingPickMode={pendingPickMode}
                      onSelectObject={setSelectedObjectId}
                      onCommand={sendCommand}
                      onOpenContextMenu={(e, target) => setContextMenu({ x: e.clientX, y: e.clientY, target })}
                      onHover={setHovered}
                      onOpenPile={(seat, pile) => setOpenPile({ seat, pile })}
                      onOpenPlayerDetails={setDetailsSeat}
                      onPickTargetObject={handlePickTargetObject}
                      onPickTargetPlayer={handlePickTargetPlayer}
                      onOptimisticMove={(id, pos) =>
                        setOptimisticPositions((prev) => ({ ...prev, [id]: pos }))
                      }
                    />
                  ))}
                </div>
              )}

              <TurnSkeletonBar
                view={view}
                mySeat={mySeat}
                selfPlayer={selfPlayer}
                onCommand={sendCommand}
                onOpenStackModal={() => setShowStackModal(true)}
                onOpenContextMenu={(e, target) => setContextMenu({ x: e.clientX, y: e.clientY, target })}
                onStartArrow={(source, label) => setPendingArrow({ source, label })}
                onHover={setHovered}
              />

              {selfPlayer && (
                <div className="self-area-wrap">
                  <div style={{ flex: 1, minHeight: 0 }}>
                    <PlayerArea
                      player={selfPlayer}
                      isSelf={true}
                      isActiveTurn={view.active_player === selfPlayer.seat}
                      hasPriority={view.priority === selfPlayer.seat}
                      mySeat={mySeat}
                      selectedObjectId={selectedObjectId}
                      optimisticPositions={optimisticPositions}
                      pendingPickMode={pendingPickMode}
                      onSelectObject={setSelectedObjectId}
                      onCommand={sendCommand}
                      onOpenContextMenu={(e, target) => setContextMenu({ x: e.clientX, y: e.clientY, target })}
                      onHover={setHovered}
                      onOpenPile={(seat, pile) => setOpenPile({ seat, pile })}
                      onOpenPlayerDetails={setDetailsSeat}
                      onPickTargetObject={handlePickTargetObject}
                      onPickTargetPlayer={handlePickTargetPlayer}
                      onOptimisticMove={(id, pos) =>
                        setOptimisticPositions((prev) => ({ ...prev, [id]: pos }))
                      }
                    />
                  </div>

                  <div
                    className={`hand-dock ${handDropHover ? 'drop-hover' : ''}`}
                    onContextMenu={(e) => {
                      e.preventDefault();
                      setContextMenu({ x: e.clientX, y: e.clientY, target: { kind: 'hand', seat: selfPlayer.seat } });
                    }}
                    onDragOver={(e) => {
                      e.preventDefault();
                      setHandDropHover(true);
                    }}
                    onDragLeave={() => setHandDropHover(false)}
                    onDrop={(e) => {
                      e.preventDefault();
                      setHandDropHover(false);
                      const rawId = e.dataTransfer.getData('application/x-quadrille-object-id');
                      if (!rawId) return;
                      const oid = parseInt(rawId, 10);
                      if (!Number.isNaN(oid)) {
                        sendCommand(cmd.moveObject(oid, ['Hand', selfPlayer.seat]));
                      }
                    }}
                  >
                    <div className="hand-toolbar">
                      <strong>Your Hand ({selfPlayer.hand.length})</strong>
                      <button onClick={() => sendCommand(cmd.draw(selfPlayer.seat, 1))}>Draw 1</button>
                      <button onClick={() => sendCommand(cmd.shuffle(selfPlayer.seat))}>Shuffle</button>
                      <button
                        onClick={() => {
                          sendCommand(cmd.searchLibrary());
                          setShowLibraryModal(true);
                        }}
                      >
                        Search Library
                      </button>
                      <button
                        onClick={() => {
                          const n = parseInt(window.prompt('Look at top N cards:', '3') ?? '', 10);
                          if (!Number.isNaN(n) && n > 0) {
                            sendCommand(cmd.lookTopLibrary(n));
                            setShowLibraryModal(true);
                          }
                        }}
                      >
                        Look Top N
                      </button>
                      <button onClick={() => sendCommand(cmd.mulligan(false))}>Mulligan</button>
                      <button onClick={() => sendCommand(cmd.revealHand(['Everyone']))}>Reveal Hand</button>
                      <span style={{ color: '#93a1b8', fontSize: 11, marginLeft: 'auto' }}>
                        Drag cards to battlefield or zone piles • Right-click for all actions
                      </span>
                    </div>

                    <div className="hand-cards">
                      {selfPlayer.hand.length === 0 ? (
                        <div style={{ color: '#93a1b8', padding: '12px 4px', alignSelf: 'center' }}>
                          Hand is empty — import a deck or draw from your library.
                        </div>
                      ) : (
                        selfPlayer.hand.map((obj) => (
                          <CardTile
                            key={obj.id}
                            obj={obj}
                            size="hand"
                            castableHint={view.castable_ids.includes(obj.id)}
                            draggable={true}
                            onHover={setHovered}
                            onDragStart={(e) => {
                              e.dataTransfer.setData('application/x-quadrille-object-id', String(obj.id));
                              e.dataTransfer.setData('application/x-quadrille-source-zone', `Hand:${selfPlayer.seat}`);
                              e.dataTransfer.effectAllowed = 'move';
                            }}
                            onDoubleClick={() => {
                              if (obj.card?.is_land) {
                                sendCommand(
                                  cmd.moveObject(obj.id, ['Battlefield', { seat: selfPlayer.seat, position: null }], false),
                                );
                              } else {
                                sendCommand(cmd.cast(obj.id));
                              }
                            }}
                            onContextMenu={(e) => {
                              e.preventDefault();
                              e.stopPropagation();
                              setContextMenu({ x: e.clientX, y: e.clientY, target: { kind: 'object', obj } });
                            }}
                          />
                        ))
                      )}
                    </div>
                  </div>
                </div>
              )}
            </>
          )}
        </div>

        <aside className="side-panel">
          <div className="side-tabs">
            <button className={sideTab === 'all' ? 'active' : ''} onClick={() => setSideTab('all')}>
              All
            </button>
            <button className={sideTab === 'actions' ? 'active' : ''} onClick={() => setSideTab('actions')}>
              Log
            </button>
            <button className={sideTab === 'chat' ? 'active' : ''} onClick={() => setSideTab('chat')}>
              Chat
            </button>
          </div>
          <div className="log-list">
            {filteredLogs.map((entry) => (
              <div key={entry.id} className={`log-item kind-${entry.kind[0]}`}>
                {entry.text}
              </div>
            ))}
            <div ref={logEndRef} />
          </div>
          <form
            className="chat-form"
            onSubmit={(e) => {
              e.preventDefault();
              if (!chatText.trim() || mySeat === null) return;
              sendCommand(cmd.chat(chatText.trim()));
              setChatText('');
            }}
          >
            <input
              value={chatText}
              onChange={(e) => setChatText(e.target.value)}
              placeholder={mySeat === null ? 'Spectators are read-only' : 'Send table chat…'}
              disabled={mySeat === null}
            />
            <button type="submit" disabled={mySeat === null || !chatText.trim()}>
              Send
            </button>
          </form>
        </aside>
      </div>

      {view && <TargetArrows arrows={view.arrows} version={version} />}
      <CardZoom hovered={hovered} />

      {contextMenu && view && (
        <ContextMenu
          x={contextMenu.x}
          y={contextMenu.y}
          target={contextMenu.target}
          mySeat={mySeat}
          players={view.players}
          onClose={() => setContextMenu(null)}
          onCommand={sendCommand}
          onStartAttach={(oid) => setPendingAttachSource(oid)}
          onStartArrow={(source, label) => setPendingArrow({ source, label })}
          onOpenLibraryLook={() => setShowLibraryModal(true)}
        />
      )}

      {showDeckImport && (
        <DeckImportModal
          onClose={() => setShowDeckImport(false)}
          onImport={handleImportDeck}
          importStatus={importStatus}
        />
      )}

      {showTokenCreator && (
        <TokenCreatorModal
          onClose={() => setShowTokenCreator(false)}
          onCreate={(card, count) => sendCommand(cmd.createToken(card, count))}
        />
      )}

      {showStackModal && (
        <StackPlaceholderModal
          onClose={() => setShowStackModal(false)}
          onAdd={(label) => sendCommand(cmd.addStackPlaceholder(label))}
        />
      )}

      {openPile && openPilePlayer && (
        <PileViewerModal
          title={`${openPilePlayer.name}'s ${
            openPile.pile === 'graveyard'
              ? 'Graveyard'
              : openPile.pile === 'exile'
                ? 'Exile'
                : 'Command Zone'
          }`}
          objects={openPileObjects}
          mySeat={mySeat}
          onClose={() => setOpenPile(null)}
          onCommand={sendCommand}
          onHover={setHovered}
        />
      )}

      {view?.library_view && showLibraryModal && (
        <LibraryViewerModal
          libraryView={view.library_view}
          onClose={() => setShowLibraryModal(false)}
          onCommand={sendCommand}
          onHover={setHovered}
        />
      )}

      {detailsPlayer && view && (
        <PlayerDetailsModal
          player={detailsPlayer}
          allPlayers={view.players}
          canEdit={mySeat !== null}
          onClose={() => setDetailsSeat(null)}
          onCommand={sendCommand}
        />
      )}

      {showCheatSheet && <CheatSheetModal onClose={() => setShowCheatSheet(false)} />}

      {toast && <div className="toast-bar">{toast}</div>}
    </div>
  );
};
