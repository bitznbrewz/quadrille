import React, { useCallback, useEffect, useMemo, useRef, useState, useSyncExternalStore } from 'react';
import {
  ALL_STEPS,
  ArrowSource,
  BotControlAction,
  BotEngine,
  BotPresetDeck,
  BotSeatInfo,
  CardRef,
  ClientMsg,
  Command,
  DeckBracketSummary,
  DeckCoverageSummary,
  QueuedBotConfig,
  RulesAction,
  RulesLegalChoice,
  RulesMode,
  RulesPlayerMeta,
  RulesStandingYield,
  RulesStateView,
  Seat,
  ServerMsg,
  VisibleLogEntry,
  VisibleObject,
  cmd,
  viewerSeat,
} from './protocol';
import {
  AtelierTheme,
  tableStore,
  useLogEntries,
  useTableUi,
  useTableView,
} from './store/tableStore';
import { sfx } from './engine/sfx';
import { StressController, createStressController } from './engine/stressFixture';
import { CardZoom } from './components/CardZoom';
import { CompileJobState, INITIAL_COMPILE_JOB_STATE } from './components/CardCoverageWidget';
import { ContextMenu, ContextMenuTarget } from './components/ContextMenu';
import { DragGhost } from './components/DragGhost';
import { HandArc } from './components/HandArc';
import {
  AddBotModal,
  CheatSheetModal,
  DeckImportModal,
  LibraryViewerModal,
  PileViewerModal,
  PlayerDetailsModal,
  StackPlaceholderModal,
  TokenCreatorModal,
} from './components/Modals';
import { OpponentFocusDrawer } from './components/OpponentFocusDrawer';
import { PlayerArea } from './components/PlayerArea';
import { RefineWorkbenchModal } from './components/RefineWorkbenchModal';
import {
  ExternalPlaysBar,
  GameOverBanner,
  RulesLobbyPanel,
  RulesPromptOverlay,
  TargetPickerOverlay,
} from './components/RulesOverlay';
import { StressHud } from './components/StressHud';
import { TurnSkeletonBar } from './components/TurnSkeletonBar';
import { VfxCanvas } from './components/VfxCanvas';

function randomRoomCode(): string {
  const words = ['lotus', 'mox', 'mana', 'guild', 'spire', 'grove', 'vault', 'spark'];
  const w = words[Math.floor(Math.random() * words.length)];
  const n = Math.floor(100 + Math.random() * 900);
  return `${w}-${n}`;
}

function getQueryParams(): { room: string; stress: string | null } {
  const params = new URLSearchParams(window.location.search);
  return {
    room: params.get('room') ?? '',
    stress: params.get('stress'),
  };
}

function sanitizeRoomCode(raw: string): string {
  const cleaned = raw
    .trim()
    .toLowerCase()
    .replace(/[^a-z0-9_-]/g, '')
    .slice(0, 48);
  return cleaned || 'lobby';
}

function tokenStorageKey(room: string): string {
  return `quadrille-table:token:${sanitizeRoomCode(room)}`;
}

const QuadrilleEmblem: React.FC<{ size?: number }> = ({ size = 16 }) => (
  <svg width={size} height={size} viewBox="0 0 24 24" fill="none" aria-hidden="true">
    <rect x="3" y="3" width="18" height="18" rx="3" stroke="var(--sig-brass)" strokeWidth="1.4" opacity="0.55" />
    <path d="M12 2.5L14.6 9.4L21.5 12L14.6 14.6L12 21.5L9.4 14.6L2.5 12L9.4 9.4L12 2.5Z" fill="var(--sig-brass)" />
    <circle cx="12" cy="12" r="2.1" fill="var(--sig-celadon)" />
  </svg>
);

const ThemeToggle: React.FC<{ theme: AtelierTheme }> = ({ theme }) => (
  <button
    type="button"
    className="theme-switch"
    onClick={() => tableStore.toggleTheme()}
    title="Switch between Nocturnal Atelier and Archival Daylight Paper"
    aria-label="Toggle Nocturnal Atelier or Archival Daylight Paper theme"
  >
    <span className={`theme-opt ${theme === 'nocturnal' ? 'is-selected' : ''}`}>Noct</span>
    <span className={`theme-opt ${theme === 'paper' ? 'is-selected' : ''}`}>Paper</span>
  </button>
);

function classifyLogTone(entry: VisibleLogEntry): string {
  if (entry.kind[0] !== 'Action') return '';
  const text = entry.text;
  if (
    /\b(takes?|deals?|dealt)\b.*\bdamage\b|\bloses?\s+\d+\s+life\b|\blife\s*[-−]\d+|\bcombat damage\b|\battacks?\b|\bblocks?\b|\bblocked\b|\beliminated\b|\bdefeated\b|\bdies\b|\bdestroyed\b|\bcommander damage\b/i.test(
      text,
    )
  ) {
    return 'log-tone-damage';
  }
  if (/\bgains?\s+\d+\s+life\b|\blife\s*\+\d+/i.test(text)) {
    return 'log-tone-heal';
  }
  if (
    /\bcasts?\b|\bresolves?\b|\bresolved\b|\bcountered\b|\btriggers?\b|\benters?\s+the\s+battlefield\b|\bplays?\s+/i.test(
      text,
    )
  ) {
    return 'log-tone-spell';
  }
  return '';
}

const PHASE_LINE_RE =
  /^.+ — (Untap|Upkeep|Draw|Main 1|Beginning of Combat|Declare Attackers|Declare Blockers|Combat Damage|End of Combat|Main 2|End Step|Cleanup)\.$/;

interface CompactLogItem {
  key: string;
  entry: VisibleLogEntry;
  text: string;
  title?: string;
}

function compactLogEntries(entries: VisibleLogEntry[]): CompactLogItem[] {
  // Pass 1: drop empty phase-transition lines (a phase header immediately followed by
  // another Turn/phase header, where zero gameplay actions occurred in between).
  const trimmed: VisibleLogEntry[] = [];
  for (let i = 0; i < entries.length; i++) {
    const cur = entries[i];
    const isPhaseOnly = cur.kind[0] === 'Turn' && PHASE_LINE_RE.test(cur.text);
    if (isPhaseOnly) {
      const next = entries[i + 1];
      if (next && next.kind[0] === 'Turn') {
        continue;
      }
    }
    trimmed.push(cur);
  }

  // Pass 2: fold consecutive draw lines by the same player (e.g., 7 opening-hand draws).
  const out: CompactLogItem[] = [];
  let i = 0;
  while (i < trimmed.length) {
    const cur = trimmed[i];
    if (cur.kind[0] === 'Action' && cur.text.endsWith(' draws a card.')) {
      const prefix = cur.text.slice(0, -' draws a card.'.length);
      let j = i + 1;
      while (
        j < trimmed.length &&
        trimmed[j].kind[0] === 'Action' &&
        trimmed[j].text === cur.text
      ) {
        j++;
      }
      const count = j - i;
      out.push({
        key: `${cur.id}-${count}`,
        entry: cur,
        text: count > 1 ? `${prefix} draws ${count} cards.` : cur.text,
      });
      i = j;
      continue;
    }

    // Fold consecutive private opening-hand draws ("Playtester draws X.") when >= 3 in a row
    const privMatch =
      cur.kind[0] === 'Action' ? cur.text.match(/^(.+?) draws (.+)\.$/) : null;
    if (privMatch && privMatch[2] !== 'a card') {
      const playerName = privMatch[1];
      const drawnCards = [privMatch[2]];
      let j = i + 1;
      while (j < trimmed.length && trimmed[j].kind[0] === 'Action') {
        const m = trimmed[j].text.match(/^(.+?) draws (.+)\.$/);
        if (m && m[1] === playerName && m[2] !== 'a card') {
          drawnCards.push(m[2]);
          j++;
        } else {
          break;
        }
      }
      if (drawnCards.length >= 3) {
        out.push({
          key: `${cur.id}-priv-${drawnCards.length}`,
          entry: cur,
          text: `${playerName} draws ${drawnCards.length} cards.`,
          title: drawnCards.join(', '),
        });
        i = j;
        continue;
      }
    }

    out.push({ key: String(cur.id), entry: cur, text: cur.text });
    i++;
  }
  return out;
}

const ChatLogPanel: React.FC<{
  mySeat: Seat | null;
  onCommand: (c: Command) => number;
}> = React.memo(({ mySeat, onCommand }) => {
  const logEntries = useLogEntries();
  const [sideTab, setSideTab] = useState<'all' | 'actions' | 'chat'>('all');
  const [chatText, setChatText] = useState('');
  const logListRef = useRef<HTMLDivElement | null>(null);

  const displayLogs = useMemo<CompactLogItem[]>(() => {
    const filtered = logEntries.filter((entry) => {
      if (sideTab === 'all') return true;
      if (sideTab === 'chat') return entry.kind[0] === 'Chat';
      return entry.kind[0] !== 'Chat';
    });
    return sideTab === 'chat'
      ? filtered.map((entry) => ({ key: String(entry.id), entry, text: entry.text }))
      : compactLogEntries(filtered);
  }, [logEntries, sideTab]);

  useEffect(() => {
    const el = logListRef.current;
    if (el) {
      el.scrollTop = el.scrollHeight;
    }
  }, [displayLogs.length]);

  return (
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
      <div className="log-list" ref={logListRef}>
        {displayLogs.map(({ key, entry, text, title }) => {
          const tone = classifyLogTone(entry);
          return (
            <div key={key} className={`log-item kind-${entry.kind[0]} ${tone}`} title={title}>
              {tone === 'log-tone-damage' && <span className="log-tone-glyph" aria-hidden="true">⚔</span>}
              {tone === 'log-tone-heal' && <span className="log-tone-glyph" aria-hidden="true">+</span>}
              {tone === 'log-tone-spell' && <span className="log-tone-glyph" aria-hidden="true">✦</span>}
              <span>{text}</span>
            </div>
          );
        })}
      </div>
      <form
        className="chat-form"
        onSubmit={(e) => {
          e.preventDefault();
          if (!chatText.trim() || mySeat === null) return;
          onCommand(cmd.chat(chatText.trim()));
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
  );
});

ChatLogPanel.displayName = 'ChatLogPanel';

export const App: React.FC = () => {
  const query = useMemo(() => getQueryParams(), []);
  const [roomInput, setRoomInput] = useState(query.room || randomRoomCode());
  const [nameInput, setNameInput] = useState(() => localStorage.getItem('quadrille-table:name') ?? '');
  const [maxSeatsInput, setMaxSeatsInput] = useState(4);
  const [joinAsSpectator, setJoinAsSpectator] = useState(false);
  const [selectedTableMode, setSelectedTableMode] = useState<'Rules_enforced' | 'Manual'>(
    'Rules_enforced',
  );

  const [joinedRoom, setJoinedRoom] = useState<string | null>(null);
  const [connected, setConnected] = useState(false);
  const [rulesState, setRulesState] = useState<RulesStateView | null>(null);
  const [choicePromptEpoch, setChoicePromptEpoch] = useState(0);
  const [pendingCardChoices, setPendingCardChoices] = useState<{
    cardId: number;
    cardName: string;
    choices: RulesLegalChoice[];
    selectedIndex: number | null;
  } | null>(null);
  // Store subscriptions — NOTE: App does NOT subscribe to hover, drag, selection, or optimistic positions!
  const { viewer, view, version, canUndo, catalog } = useTableView();
  const ui = useTableUi();
  const sfxEnabled = useSyncExternalStore(sfx.subscribe, sfx.isEnabled);

  useEffect(() => {
    document.documentElement.dataset.theme = ui.theme;
  }, [ui.theme]);

  const [maxSeats, setMaxSeats] = useState(4);
  const [botSeats, setBotSeats] = useState<BotSeatInfo[]>([]);
  const [hasHumanPlayers, setHasHumanPlayers] = useState(false);
  const [botPresets, setBotPresets] = useState<BotPresetDeck[]>([]);
  const [sparkyDefaultHost, setSparkyDefaultHost] = useState('');
  const [lobbyBots, setLobbyBots] = useState<Record<number, QueuedBotConfig>>({});
  const [addBotModalTarget, setAddBotModalTarget] = useState<
    null | { mode: 'lobby'; slotIndex: number } | { mode: 'table'; seatNumber: number }
  >(null);
  const [addingBot, setAddingBot] = useState(false);
  const [contextMenu, setContextMenu] = useState<{ x: number; y: number; target: ContextMenuTarget } | null>(null);
  const [showDeckImport, setShowDeckImport] = useState(false);
  const [showRefineWorkbench, setShowRefineWorkbench] = useState(false);
  const [importStatus, setImportStatus] = useState<{
    loading: boolean;
    importedCards?: number;
    warnings?: string[];
    bracket?: DeckBracketSummary | null;
    coverage?: DeckCoverageSummary | null;
  }>({
    loading: false,
  });
  const [compileState, setCompileState] = useState<CompileJobState>(INITIAL_COMPILE_JOB_STATE);
  const [myDeckBracket, setMyDeckBracket] = useState<DeckBracketSummary | null>(null);
  const [showTokenCreator, setShowTokenCreator] = useState(false);
  const [showStackModal, setShowStackModal] = useState(false);
  const [showCheatSheet, setShowCheatSheet] = useState(false);
  const [openPile, setOpenPile] = useState<{ seat: Seat; pile: 'graveyard' | 'exile' | 'command' } | null>(null);
  const [detailsSeat, setDetailsSeat] = useState<Seat | null>(null);
  const [showLibraryModal, setShowLibraryModal] = useState(true);

  const [pendingAttachSource, setPendingAttachSource] = useState<number | null>(null);
  const [pendingArrow, setPendingArrow] = useState<{ source: ArrowSource; label: string } | null>(null);

  const [dismissedAlertsKey, setDismissedAlertsKey] = useState<string>('');
  const [toast, setToast] = useState<string | null>(null);

  const wsRef = useRef<WebSocket | null>(null);
  const stressCtrlRef = useRef<StressController | null>(null);
  const seqRef = useRef(1);
  const reconnectTimerRef = useRef<number | null>(null);
  const keepaliveTimerRef = useRef<number | null>(null);
  const pendingLobbyBotsRef = useRef<QueuedBotConfig[]>([]);
  const pendingAddBotRef = useRef<{ seq: number; prevBotCount: number } | null>(null);
  const botSeatsCountRef = useRef(0);
  const pendingDesiredRulesModeRef = useRef<RulesMode | null>(null);
  const pendingInitModeSeqRef = useRef<number | null>(null);
  const compileSeqRef = useRef<number | null>(null);
  const compileTargetSeatRef = useRef<Seat | null>(null);
  const rulesStateRef = useRef<RulesStateView | null>(null);
  rulesStateRef.current = rulesState;

  useEffect(() => {
    fetch('/api/bot-presets')
      .then((res) => (res.ok ? res.json() : null))
      .then((data: { sparky_default_host?: string; presets?: BotPresetDeck[] } | null) => {
        if (!data) return;
        if (typeof data.sparky_default_host === 'string') {
          setSparkyDefaultHost(data.sparky_default_host);
        }
        if (Array.isArray(data.presets)) setBotPresets(data.presets);
      })
      .catch(() => {
        // presets will also arrive over WebSocket once joined
      });
  }, []);

  const showToast = useCallback((msg: string) => {
    setToast(msg);
    window.setTimeout(() => {
      setToast((prev) => (prev === msg ? null : prev));
    }, 3600);
  }, []);

  const resetCompileState = useCallback(() => {
    compileSeqRef.current = null;
    compileTargetSeatRef.current = null;
    setCompileState(INITIAL_COMPILE_JOB_STATE);
  }, []);

  const stopNetwork = useCallback(() => {
    if (reconnectTimerRef.current !== null) {
      clearTimeout(reconnectTimerRef.current);
      reconnectTimerRef.current = null;
    }
    if (keepaliveTimerRef.current !== null) {
      clearInterval(keepaliveTimerRef.current);
      keepaliveTimerRef.current = null;
    }
    pendingInitModeSeqRef.current = null;
    if (wsRef.current) {
      const ws = wsRef.current;
      wsRef.current = null;
      ws.close();
    }
  }, []);

  const sendMsg = useCallback((msg: ClientMsg) => {
    const ws = wsRef.current;
    if (ws && ws.readyState === WebSocket.OPEN) {
      ws.send(JSON.stringify(msg));
    }
  }, []);

  const sendCommand = useCallback(
    (command: Command): number => {
      const seq = seqRef.current++;
      if (stressCtrlRef.current) {
        const nextPayload = stressCtrlRef.current.dispatch(seq, command);
        tableStore.applyServerView(nextPayload);
        return seq;
      }
      sendMsg(['Command', { seq, command }]);
      return seq;
    },
    [sendMsg],
  );

  const startStressMode = useCallback(() => {
    stopNetwork();
    tableStore.resetSession();
    botSeatsCountRef.current = 0;
    pendingAddBotRef.current = null;
    pendingDesiredRulesModeRef.current = null;
    setRulesState(null);
    setPendingCardChoices(null);
    setAddingBot(false);
    setHasHumanPlayers(false);
    setBotSeats([]);
    setMyDeckBracket(null);
    setImportStatus({ loading: false });
    resetCompileState();
    const ctrl = createStressController();
    stressCtrlRef.current = ctrl;
    tableStore.setStressMode(true);
    tableStore.setChatDrawerOpen(false);
    tableStore.setViewer(['Seat', 0]);
    setMaxSeats(6);
    setJoinedRoom('stress-6p');
    setConnected(true);
    tableStore.applyServerView(ctrl.initialPayload());
    showToast('Loaded 6-Player × 40-Permanent Stress Fixture (240 objects)');
  }, [stopNetwork, showToast, resetCompileState]);

  const exitStressMode = useCallback(() => {
    stressCtrlRef.current = null;
    tableStore.setStressMode(false);
    tableStore.resetSession();
    setRulesState(null);
    setPendingCardChoices(null);
    setMyDeckBracket(null);
    setImportStatus({ loading: false });
    resetCompileState();
    setJoinedRoom(null);
    setConnected(false);
    const url = new URL(window.location.href);
    url.searchParams.delete('stress');
    window.history.replaceState({}, '', url.toString());
  }, [resetCompileState]);

  const sendSetRulesMode = useCallback(
    (mode: RulesMode) => {
      const seq = seqRef.current++;
      sendMsg(['Set_rules_mode', { seq, mode }]);
    },
    [sendMsg],
  );

  const sendLoadPresetDeck = useCallback(
    (preset_id: string) => {
      resetCompileState();
      const seq = seqRef.current++;
      sendMsg(['Load_preset_deck', { seq, preset_id }]);
    },
    [sendMsg, resetCompileState],
  );

  const sendFillBotsAndStartRules = useCallback(
    (engine: BotEngine) => {
      const seq = seqRef.current++;
      sendMsg(['Fill_bots_and_start_rules', { seq, engine }]);
    },
    [sendMsg],
  );

  const sendStartRulesGame = useCallback(
    (seed: number | null = null) => {
      const seq = seqRef.current++;
      sendMsg(['Start_rules_game', { seq, seed }]);
    },
    [sendMsg],
  );

  const sendRulesAction = useCallback(
    (action: RulesAction) => {
      const seq = seqRef.current++;
      setPendingCardChoices(null);
      if (action[0] === 'Choose_option_indices') {
        setChoicePromptEpoch((n) => n + 1);
      }
      sendMsg(['Rules_action', { seq, action }]);
    },
    [sendMsg],
  );

  const sendSetStandingYield = useCallback(
    (standing_yield: RulesStandingYield | null) => {
      const seq = seqRef.current++;
      sendMsg(['Set_rules_standing_yield', { seq, standing_yield }]);
    },
    [sendMsg],
  );

  const sendSetHoldPriority = useCallback(
    (hold_priority: boolean) => {
      const seq = seqRef.current++;
      sendMsg(['Set_rules_hold_priority', { seq, hold_priority }]);
    },
    [sendMsg],
  );

  const sendSetMaxSeats = useCallback(
    (nextMaxSeats: number) => {
      const seq = seqRef.current++;
      sendMsg(['Set_max_seats', { seq, max_seats: nextMaxSeats }]);
    },
    [sendMsg],
  );

  const sendAddBot = useCallback(
    (cfg: QueuedBotConfig) => {
      const ws = wsRef.current;
      if (!ws || ws.readyState !== WebSocket.OPEN) {
        pendingAddBotRef.current = null;
        setAddingBot(false);
        showToast('Cannot add bot: not connected to server.');
        return;
      }
      const seq = seqRef.current++;
      pendingAddBotRef.current = { seq, prevBotCount: botSeatsCountRef.current };
      setAddingBot(true);
      ws.send(
        JSON.stringify([
          'Add_bot',
          {
            seq,
            name: cfg.name,
            persona: [cfg.persona],
            engine: [cfg.engine],
            deck: cfg.deck,
            spark_host: cfg.spark_host,
          },
        ] as ClientMsg),
      );
    },
    [showToast],
  );

  const sendControlBot = useCallback(
    (seat: Seat, action: BotControlAction) => {
      const seq = seqRef.current++;
      sendMsg(['Control_bot', { seq, seat, action }]);
    },
    [sendMsg],
  );

  const connectToRoom = useCallback(
    (roomCode: string, displayName: string, maxSeats: number, asSpectator: boolean) => {
      stressCtrlRef.current = null;
      tableStore.setStressMode(false);

      const cleanRoom = roomCode.trim()
        ? sanitizeRoomCode(roomCode)
        : sanitizeRoomCode(randomRoomCode());
      const cleanName = displayName.trim() || 'Player';
      localStorage.setItem('quadrille-table:name', cleanName);

      const url = new URL(window.location.href);
      url.searchParams.set('room', cleanRoom);
      url.searchParams.delete('stress');
      window.history.replaceState({}, '', url.toString());

      botSeatsCountRef.current = 0;
      pendingAddBotRef.current = null;
      setRulesState(null);
      setPendingCardChoices(null);
      setAddingBot(false);
      setHasHumanPlayers(false);
      setBotSeats([]);
      setMyDeckBracket(null);
      setImportStatus({ loading: false });
      resetCompileState();
      setJoinedRoom(cleanRoom);

      const openWs = () => {
        const proto = window.location.protocol === 'https:' ? 'wss:' : 'ws:';
        const ws = new WebSocket(`${proto}//${window.location.host}/ws`);
        wsRef.current = ws;

        ws.onopen = () => {
          setConnected(true);
          tableStore.clearAllOptimistic();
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

          // 25s WebSocket keepalive ping so idle tunnels never drop
          if (keepaliveTimerRef.current !== null) clearInterval(keepaliveTimerRef.current);
          keepaliveTimerRef.current = window.setInterval(() => {
            if (ws.readyState === WebSocket.OPEN) {
              const ping: ClientMsg = ['Ping', { ts: Date.now() }];
              ws.send(JSON.stringify(ping));
            }
          }, 25_000);
        };

        ws.onmessage = (ev) => {
          try {
            const msg = JSON.parse(ev.data) as ServerMsg;
            if (msg[0] === 'Welcome') {
              const w = msg[1];
              tableStore.setViewer(w.viewer);
              setMaxSeats(w.max_seats);
              if (w.token) {
                localStorage.setItem(tokenStorageKey(w.room), w.token);
              }
              const flushQueuedBots = () => {
                if (pendingLobbyBotsRef.current.length > 0 && ws.readyState === WebSocket.OPEN) {
                  const queued = [...pendingLobbyBotsRef.current];
                  pendingLobbyBotsRef.current = [];
                  for (const botCfg of queued) {
                    const seq = seqRef.current++;
                    ws.send(
                      JSON.stringify([
                        'Add_bot',
                        {
                          seq,
                          name: botCfg.name,
                          persona: [botCfg.persona],
                          engine: [botCfg.engine],
                          deck: botCfg.deck,
                          spark_host: botCfg.spark_host,
                        },
                      ] as ClientMsg),
                    );
                  }
                }
              };
              const desired = pendingDesiredRulesModeRef.current;
              pendingDesiredRulesModeRef.current = null;
              if (desired && ws.readyState === WebSocket.OPEN) {
                const seq = seqRef.current++;
                pendingInitModeSeqRef.current = seq;
                ws.send(JSON.stringify(['Init_rules_mode', { seq, mode: desired }] as ClientMsg));
              } else {
                flushQueuedBots();
              }
            } else if (msg[0] === 'Rules_state') {
              const rs = msg[1];
              setRulesState(rs);
            } else if (msg[0] === 'Bots') {
              const b = msg[1];
              botSeatsCountRef.current = b.bots.length;
              setBotSeats(b.bots);
              setHasHumanPlayers(Boolean(b.has_human_players));
              setMaxSeats(b.max_seats);
              setBotPresets(b.presets);
              setSparkyDefaultHost(b.sparky_default_host);
              if (pendingAddBotRef.current !== null) {
                if (b.bots.length > pendingAddBotRef.current.prevBotCount) {
                  pendingAddBotRef.current = null;
                  setAddingBot(false);
                } else if (b.bots.length < pendingAddBotRef.current.prevBotCount) {
                  pendingAddBotRef.current = {
                    ...pendingAddBotRef.current,
                    prevBotCount: b.bots.length,
                  };
                }
              }
            } else if (msg[0] === 'View') {
              const payload = msg[1];
              tableStore.applyServerView(payload);
              if (payload.view.library_view) {
                setShowLibraryModal(true);
              }
              if (
                pendingInitModeSeqRef.current !== null &&
                payload.ack_seq === pendingInitModeSeqRef.current
              ) {
                pendingInitModeSeqRef.current = null;
                if (pendingLobbyBotsRef.current.length > 0 && ws.readyState === WebSocket.OPEN) {
                  const queued = [...pendingLobbyBotsRef.current];
                  pendingLobbyBotsRef.current = [];
                  for (const botCfg of queued) {
                    const seq = seqRef.current++;
                    ws.send(
                      JSON.stringify([
                        'Add_bot',
                        {
                          seq,
                          name: botCfg.name,
                          persona: [botCfg.persona],
                          engine: [botCfg.engine],
                          deck: botCfg.deck,
                          spark_host: botCfg.spark_host,
                        },
                      ] as ClientMsg),
                    );
                  }
                }
              }
            } else if (msg[0] === 'Log') {
              tableStore.mergeLogs(msg[1].entries, false);
            } else if (msg[0] === 'Import_result') {
              const bracket = msg[1].bracket ?? null;
              const coverage = msg[1].coverage ?? null;
              resetCompileState();
              setImportStatus({
                loading: false,
                importedCards: msg[1].imported_cards,
                warnings: msg[1].warnings,
                bracket,
                coverage,
              });
              setMyDeckBracket(bracket);
              if (bracket) {
                showToast(
                  `Imported ${msg[1].imported_cards} cards · Bracket ${bracket.estimated_bracket} (${bracket.tier_name})`,
                );
              } else {
                showToast(`Imported ${msg[1].imported_cards} cards.`);
              }
            } else if (msg[0] === 'Compile_missing_progress') {
              const p = msg[1];
              if (compileSeqRef.current === p.seq) {
                setCompileState((prev) => ({
                  ...prev,
                  active: true,
                  completed: p.completed,
                  total: p.total,
                  currentCard: p.current_card,
                  stage: p.stage,
                }));
              }
            } else if (msg[0] === 'Compile_missing_result') {
              const r = msg[1];
              if (compileSeqRef.current === r.seq) {
                compileSeqRef.current = null;
                const jobTargetSeat = compileTargetSeatRef.current;
                setCompileState((prev) => ({
                  ...prev,
                  active: false,
                  completed: prev.total > 0 ? prev.total : r.results.length,
                  currentCard: null,
                  stage: ['Complete'],
                  result: {
                    catalog_added: r.catalog_added,
                    rules_compiled: r.rules_compiled,
                    rules_failed: r.rules_failed,
                    results: r.results,
                    warnings: r.warnings,
                  },
                  error: null,
                }));
                if (jobTargetSeat === null) {
                  if (r.updated_bracket) {
                    setMyDeckBracket(r.updated_bracket);
                  }
                  setImportStatus((prev) => ({
                    ...prev,
                    bracket: r.updated_bracket ?? prev.bracket,
                    coverage: r.updated_coverage ?? prev.coverage,
                  }));
                }
                const failedNote = r.rules_failed > 0 ? ` (${r.rules_failed} failed)` : '';
                showToast(
                  `✦ Forged ${r.catalog_added} catalog · ${r.rules_compiled} CR rules${failedNote}`,
                );
              }
            } else if (msg[0] === 'Error') {
              if (msg[1].seq !== null && msg[1].seq !== undefined) {
                tableStore.clearOptimisticUpToSeq(msg[1].seq);
                if (pendingAddBotRef.current && pendingAddBotRef.current.seq === msg[1].seq) {
                  pendingAddBotRef.current = null;
                  setAddingBot(false);
                }
                if (compileSeqRef.current === msg[1].seq) {
                  compileSeqRef.current = null;
                  setCompileState((prev) => ({
                    ...prev,
                    active: false,
                    currentCard: null,
                    error: msg[1].message,
                  }));
                }
              } else if (pendingAddBotRef.current) {
                pendingAddBotRef.current = null;
                setAddingBot(false);
              }
              setImportStatus((prev) => (prev.loading ? { ...prev, loading: false } : prev));
              showToast(`Server: ${msg[1].message}`);
            }
          } catch {
            // ignore malformed frame
          }
        };

        ws.onclose = () => {
          setConnected(false);
          pendingAddBotRef.current = null;
          setAddingBot(false);
          setImportStatus((prev) => (prev.loading ? { ...prev, loading: false } : prev));
          resetCompileState();
          if (keepaliveTimerRef.current !== null) {
            clearInterval(keepaliveTimerRef.current);
            keepaliveTimerRef.current = null;
          }
          if (wsRef.current === ws) {
            reconnectTimerRef.current = window.setTimeout(() => {
              openWs();
            }, 1500);
          }
        };
      };

      stopNetwork();
      openWs();
    },
    [showToast, stopNetwork, resetCompileState],
  );

  // Auto-launch ?stress=6p OR auto-rejoin ?room= with saved token
  useEffect(() => {
    if (query.stress === '6p' || query.stress === '1' || query.stress === 'true') {
      startStressMode();
    } else if (query.room) {
      const cleanQueryRoom = sanitizeRoomCode(query.room);
      const savedToken = localStorage.getItem(tokenStorageKey(cleanQueryRoom));
      const savedName = localStorage.getItem('quadrille-table:name');
      if (savedToken && savedName) {
        connectToRoom(cleanQueryRoom, savedName, 4, false);
      }
    }
    return () => {
      stopNetwork();
    };
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, []);

  const mySeat = viewer ? viewerSeat(viewer) : null;
  const selfPlayer = useMemo(
    () => (view && mySeat !== null ? view.players.find((p) => p.seat === mySeat) ?? null : null),
    [view, mySeat],
  );
  const opponents = useMemo(
    () => (view ? view.players.filter((p) => (mySeat !== null ? p.seat !== mySeat : true)) : []),
    [view, mySeat],
  );
  const castableSet = useMemo(() => new Set(view?.castable_ids ?? []), [view?.castable_ids]);

  const isRulesEnforced = rulesState?.mode[0] === 'Rules_enforced';
  const isRulesLobby = Boolean(isRulesEnforced && rulesState?.phase[0] === 'Lobby');
  const isRulesActive = Boolean(isRulesEnforced && rulesState?.phase[0] === 'Active');
  const isRulesFinished = Boolean(isRulesEnforced && rulesState?.phase[0] === 'Finished');
  const isRulesLocked = isRulesActive || isRulesFinished;

  const playableCardSet = useMemo(
    () => new Set(rulesState?.playable_card_ids ?? []),
    [rulesState?.playable_card_ids],
  );

  const priorityChoices = useMemo<RulesLegalChoice[]>(() => {
    if (!isRulesActive || rulesState?.pending_prompt?.[0] !== 'Priority') return [];
    return rulesState.pending_prompt[1].choices;
  }, [isRulesActive, rulesState?.pending_prompt]);

  const selfBattlefieldIds = useMemo(
    () => new Set((selfPlayer?.battlefield ?? []).map((o) => o.id)),
    [selfPlayer?.battlefield],
  );

  const playableCardLabels = useMemo(() => {
    const map = new Map<number, string>();
    for (const c of priorityChoices) {
      if (c.kind[0] === 'Play_land') {
        map.set(c.kind[1].card_id, 'LAND');
      } else if (c.kind[0] === 'Cast_spell') {
        const cid = c.kind[1].card_id;
        map.set(cid, selfBattlefieldIds.has(cid) ? 'ACT' : 'CAST');
      }
    }
    return map;
  }, [priorityChoices, selfBattlefieldIds]);

  const externalPriorityChoices = useMemo<RulesLegalChoice[]>(() => {
    if (!isRulesActive || !selfPlayer || priorityChoices.length === 0) return [];
    const directIds = new Set<number>([
      ...selfPlayer.hand.map((o) => o.id),
      ...selfPlayer.command.map((o) => o.id),
      ...selfPlayer.battlefield.map((o) => o.id),
    ]);
    return priorityChoices.filter(
      (c) =>
        (c.kind[0] === 'Play_land' || c.kind[0] === 'Cast_spell') &&
        !directIds.has(c.kind[1].card_id),
    );
  }, [isRulesActive, selfPlayer, priorityChoices]);

  const rulesPlayerMetaBySeat = useMemo(() => {
    const map = new Map<Seat, RulesPlayerMeta>();
    for (const pm of rulesState?.players_meta ?? []) {
      map.set(pm.seat, pm);
    }
    return map;
  }, [rulesState?.players_meta]);

  const attackingIds = useMemo(
    () => new Set((rulesState?.combat.attackers ?? []).map((a) => a.attacker)),
    [rulesState?.combat.attackers],
  );
  const blockingIds = useMemo(
    () => new Set((rulesState?.combat.blockers ?? []).map((b) => b.blocker)),
    [rulesState?.combat.blockers],
  );

  const pendingPromptKey = useMemo(
    () => JSON.stringify(rulesState?.pending_prompt ?? null),
    [rulesState?.pending_prompt],
  );

  // Automatically close Target Picker only when the server prompt structurally changes
  useEffect(() => {
    setPendingCardChoices(null);
  }, [pendingPromptKey]);

  const needsTargetOrChoiceConfirmation = useCallback((choices: RulesLegalChoice[]): boolean => {
    if (choices.length > 1) return true;
    if (choices.length === 1) {
      const only = choices[0];
      return only.kind[0] === 'Cast_spell' && only.kind[1].target !== null;
    }
    return false;
  }, []);

  const rulesLegalTargets = useMemo(() => {
    if (!isRulesActive || !pendingCardChoices) return null;
    const legalObjectIds = new Set<number>();
    const legalSeats = new Set<Seat>();
    const legalStackIds = new Set<number>();
    for (const c of pendingCardChoices.choices) {
      if (c.kind[0] !== 'Cast_spell') continue;
      const tgt = c.kind[1].target;
      if (!tgt) continue;
      if (tgt[0] === 'Permanent') legalObjectIds.add(tgt[1]);
      else if (tgt[0] === 'Player') legalSeats.add(tgt[1]);
      else if (tgt[0] === 'Stack_item') legalStackIds.add(tgt[1]);
    }
    if (legalObjectIds.size === 0 && legalSeats.size === 0 && legalStackIds.size === 0) {
      return null;
    }
    return { legalObjectIds, legalSeats, legalStackIds };
  }, [isRulesActive, pendingCardChoices?.choices]);

  const rulesSelectedTarget = useMemo(() => {
    if (!isRulesActive || !pendingCardChoices || pendingCardChoices.selectedIndex === null) {
      return { selectedObjectId: null as number | null, selectedSeat: null as Seat | null, selectedStackId: null as number | null };
    }
    const selectedChoice =
      pendingCardChoices.choices.find((c) => c.index === pendingCardChoices.selectedIndex) ?? null;
    const selectedTarget =
      selectedChoice && selectedChoice.kind[0] === 'Cast_spell' ? selectedChoice.kind[1].target : null;
    return {
      selectedObjectId: selectedTarget?.[0] === 'Permanent' ? selectedTarget[1] : null,
      selectedSeat: selectedTarget?.[0] === 'Player' ? selectedTarget[1] : null,
      selectedStackId: selectedTarget?.[0] === 'Stack_item' ? selectedTarget[1] : null,
    };
  }, [isRulesActive, pendingCardChoices]);

  const handleSelectPendingChoiceIndex = useCallback((choiceIndex: number) => {
    setPendingCardChoices((prev) =>
      prev
        ? {
            ...prev,
            selectedIndex: choiceIndex,
          }
        : null,
    );
  }, []);

  const handleConfirmPendingChoice = useCallback(() => {
    if (!pendingCardChoices || pendingCardChoices.selectedIndex === null) return;
    const chosen = pendingCardChoices.choices.find(
      (c) => c.index === pendingCardChoices.selectedIndex,
    );
    if (!chosen) return;
    if (chosen.kind[0] === 'Play_land') sfx.drop();
    else sfx.cast();
    sendRulesAction(['Choose_legal_index', { index: chosen.index }]);
  }, [pendingCardChoices, sendRulesAction]);

  const handleRulesCardClick = useCallback(
    (obj: VisibleObject, card: CardRef | null, isPlayable: boolean) => {
      if (!isRulesActive || !rulesState || !view) return;

      if (isPlayable) {
        const matching = priorityChoices.filter(
          (c) =>
            (c.kind[0] === 'Play_land' && c.kind[1].card_id === obj.id) ||
            (c.kind[0] === 'Cast_spell' && c.kind[1].card_id === obj.id),
        );
        if (matching.length === 0) {
          showToast('No legal play available for that card right now.');
          return;
        }
        if (needsTargetOrChoiceConfirmation(matching)) {
          setPendingCardChoices({
            cardId: obj.id,
            cardName: card?.name ?? 'Spell',
            choices: matching,
            selectedIndex: null,
          });
          return;
        }
        if (matching[0].kind[0] === 'Play_land') {
          sfx.drop();
        } else {
          sfx.cast();
        }
        sendRulesAction(['Choose_legal_index', { index: matching[0].index }]);
        return;
      }

      // Explain why the card isn't currently playable
      const promptKind = rulesState.pending_prompt?.[0];
      if (promptKind === 'Declare_attackers') {
        showToast('Finish declaring attackers before playing cards.');
        return;
      }
      if (promptKind === 'Declare_blockers') {
        showToast('Finish declaring blockers before playing cards.');
        return;
      }
      if (promptKind === 'Choose_options') {
        showToast('Complete the active choice prompt first.');
        return;
      }
      if (mySeat === null || rulesState.awaiting_seat !== mySeat || promptKind !== 'Priority') {
        showToast('Waiting for priority.');
        return;
      }

      const stepKey = view.step[0];
      const stepLabel = ALL_STEPS.find((s) => s.key === stepKey)?.label ?? stepKey;
      const isMainPhase = stepKey === 'First_main' || stepKey === 'Second_main';
      if (card?.is_land) {
        if (view.active_player !== mySeat) {
          showToast("Can't play lands on another player's turn.");
        } else if (!isMainPhase) {
          showToast(`Can't play lands during ${stepLabel} — Main phase only.`);
        } else if (view.stack.length > 0) {
          showToast("Can't play lands while the stack isn't empty.");
        } else {
          showToast("You've already played a land this turn.");
        }
        return;
      }

      const typeLower = (card?.type_line ?? '').toLowerCase();
      const oracleLower = (card?.oracle_text ?? '').toLowerCase();
      const isInstantSpeed = typeLower.includes('instant') || oracleLower.includes('flash');
      if (!isInstantSpeed) {
        if (view.active_player !== mySeat) {
          showToast("Can't cast sorcery-speed spells on another player's turn.");
        } else if (!isMainPhase) {
          showToast(`Can't play during ${stepLabel} — Main phase or Instant/Flash only.`);
        } else if (view.stack.length > 0) {
          showToast("Can't cast sorcery-speed spells while the stack isn't empty.");
        } else {
          showToast('Not enough mana or no legal target.');
        }
      } else {
        showToast('Not enough mana, timing not legal, or no legal target.');
      }
    },
    [
      isRulesActive,
      rulesState,
      view,
      priorityChoices,
      needsTargetOrChoiceConfirmation,
      sendRulesAction,
      mySeat,
      showToast,
    ],
  );

  const focusedOpponent = useMemo(
    () =>
      ui.focusedOpponentSeat !== null && view
        ? view.players.find((p) => p.seat === ui.focusedOpponentSeat) ?? null
        : null,
    [ui.focusedOpponentSeat, view],
  );

  const totalBattlefieldObjects = useMemo(
    () => (view ? view.players.reduce((sum, p) => sum + p.battlefield.length, 0) : 0),
    [view],
  );

  // Keyboard shortcuts (reads hovered & selectedIds imperatively from tableStore!)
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
      if (showRefineWorkbench) {
        if (e.key === 'Escape') {
          setShowRefineWorkbench(false);
        }
        return;
      }
      if (e.key === '?' || (e.shiftKey && e.key === '/')) {
        e.preventDefault();
        setShowCheatSheet((v) => !v);
        return;
      }
      if (e.key === 'Escape') {
        setPendingCardChoices(null);
        setPendingAttachSource(null);
        setPendingArrow(null);
        setContextMenu(null);
        tableStore.setFocusedOpponent(null);
        tableStore.clearSelection();
        return;
      }
      if (e.key.toLowerCase() === 'm' && !e.metaKey && !e.ctrlKey && !e.altKey) {
        e.preventDefault();
        const next = sfx.toggle();
        showToast(next ? 'Sound effects ON' : 'Sound effects muted');
        return;
      }
      if (mySeat === null) return;

      // In Rules-Enforced mode (Lobby, Active, or Finished), manual sandbox hotkeys are disabled.
      // Enter confirms a selected target in Target Picker (unless focus is on Cancel).
      // Space passes CR priority only during an active Priority prompt when not on a button/link or Target Picker.
      if (isRulesEnforced) {
        const isInteractiveTarget =
          target && (target.tagName === 'BUTTON' || target.tagName === 'A');
        const isCancelBtn =
          target instanceof HTMLElement && target.dataset.targetCancel === 'true';
        if (
          !isCancelBtn &&
          pendingCardChoices &&
          pendingCardChoices.selectedIndex !== null &&
          !e.metaKey &&
          !e.ctrlKey &&
          !e.altKey &&
          e.key === 'Enter'
        ) {
          e.preventDefault();
          handleConfirmPendingChoice();
          return;
        }
        if (
          !isInteractiveTarget &&
          !pendingCardChoices &&
          !e.metaKey &&
          !e.ctrlKey &&
          !e.altKey &&
          (e.code === 'Space' || e.key === ' ')
        ) {
          if (isRulesActive && rulesState?.pending_prompt?.[0] === 'Priority') {
            e.preventDefault();
            sendRulesAction(['Pass', { standing_yield: null }]);
          }
        }
        return;
      }

      if ((e.metaKey || e.ctrlKey) && e.key.toLowerCase() === 'z') {
        e.preventDefault();
        sfx.undo();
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
        sfx.draw();
        sendCommand(cmd.draw(mySeat, 1));
      } else if (k === 'u') {
        e.preventDefault();
        sfx.tap(false);
        sendCommand(cmd.untapAll(mySeat));
      } else if (k === 'z') {
        e.preventDefault();
        sfx.undo();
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
        const selected = tableStore.getSelectedIds();
        const allBf = view.players.flatMap((p) => p.battlefield);

        if (selected.size > 1) {
          const targets = allBf.filter((o) => selected.has(o.id));
          if (targets.length > 0) {
            e.preventDefault();
            const shouldTap = targets.some((o) => !o.tapped);
            sfx.tap(shouldTap);
            for (const o of targets) {
              if (shouldTap && !o.tapped) sendCommand(cmd.tap(o.id));
              else if (!shouldTap && o.tapped) sendCommand(cmd.untap(o.id));
            }
          }
          return;
        }

        const hoveredObj = tableStore.getHovered()?.obj;
        const singleSelectedId = selected.size === 1 ? Array.from(selected)[0] : null;
        const targetObj =
          (hoveredObj && hoveredObj.zone[0] === 'Battlefield' ? hoveredObj : undefined) ??
          (singleSelectedId !== null ? allBf.find((o) => o.id === singleSelectedId) : undefined);

        if (targetObj && targetObj.zone[0] === 'Battlefield') {
          e.preventDefault();
          const nextTapped = !targetObj.tapped;
          sfx.tap(nextTapped);
          sendCommand(nextTapped ? cmd.tap(targetObj.id) : cmd.untap(targetObj.id));
        }
      }
    };
    window.addEventListener('keydown', onKeyDown);
    return () => window.removeEventListener('keydown', onKeyDown);
  }, [
    joinedRoom,
    view,
    mySeat,
    isRulesEnforced,
    isRulesActive,
    pendingCardChoices,
    handleConfirmPendingChoice,
    rulesState?.pending_prompt,
    sendRulesAction,
    sendCommand,
    showToast,
    showRefineWorkbench,
  ]);

  const handleImportDeck = useCallback(
    (decklist_text: string, shuffle_and_draw_opening: boolean) => {
      if (stressCtrlRef.current) {
        showToast('Deck import requires a live server room.');
        return;
      }
      resetCompileState();
      setImportStatus((prev) => ({
        loading: true,
        bracket: prev.bracket,
        coverage: prev.coverage,
      }));
      const seq = seqRef.current++;
      sendMsg(['Import_deck', { seq, decklist_text, shuffle_and_draw_opening }]);
    },
    [sendMsg, showToast, resetCompileState],
  );

  const handleCompileMissing = useCallback(
    (opts: { compileCatalog: boolean; compileRules: boolean; targetSeat?: Seat | null }) => {
      if (stressCtrlRef.current) {
        showToast('Card compilation requires a live server room.');
        return;
      }
      const ws = wsRef.current;
      if (!ws || ws.readyState !== WebSocket.OPEN) {
        showToast('Cannot compile cards: not connected to server.');
        return;
      }
      const seq = seqRef.current++;
      const targetSeat = opts.targetSeat ?? null;
      compileSeqRef.current = seq;
      compileTargetSeatRef.current = targetSeat;
      setCompileState({
        active: true,
        seq,
        targetSeat,
        completed: 0,
        total: 0,
        currentCard: null,
        stage: ['Queued'],
        result: null,
        error: null,
      });
      sendMsg([
        'Compile_missing_cards',
        {
          seq,
          compile_catalog: opts.compileCatalog,
          compile_rules: opts.compileRules,
          target_seat: targetSeat,
        },
      ]);
    },
    [sendMsg, showToast],
  );

  const selectMatchingChoice = useCallback((matches: RulesLegalChoice[]) => {
    setPendingCardChoices((prev) => {
      if (!prev || matches.length === 0) return prev;
      const curPos = matches.findIndex((m) => m.index === prev.selectedIndex);
      const nextChoice =
        curPos === -1 ? matches[0] : matches[(curPos + 1) % matches.length];
      return { ...prev, selectedIndex: nextChoice.index };
    });
  }, []);

  const handlePickTargetObject = useCallback(
    (targetObjectId: number) => {
      if (isRulesActive && pendingCardChoices && rulesLegalTargets) {
        const matches = pendingCardChoices.choices.filter(
          (c) =>
            c.kind[0] === 'Cast_spell' &&
            c.kind[1].target !== null &&
            c.kind[1].target[0] === 'Permanent' &&
            c.kind[1].target[1] === targetObjectId,
        );
        if (matches.length > 0) {
          selectMatchingChoice(matches);
        } else {
          showToast(`Not a legal target for ${pendingCardChoices.cardName}.`);
        }
        return;
      }
      if (pendingAttachSource !== null) {
        sendCommand(cmd.attach(pendingAttachSource, targetObjectId));
        setPendingAttachSource(null);
      } else if (pendingArrow !== null) {
        sendCommand(cmd.addTargetArrow(pendingArrow.source, ['Object', targetObjectId]));
        setPendingArrow(null);
      }
    },
    [
      isRulesActive,
      pendingCardChoices,
      rulesLegalTargets,
      selectMatchingChoice,
      pendingAttachSource,
      pendingArrow,
      sendCommand,
      showToast,
    ],
  );

  const handlePickTargetPlayer = useCallback(
    (targetSeat: Seat) => {
      if (isRulesActive && pendingCardChoices && rulesLegalTargets) {
        const matches = pendingCardChoices.choices.filter(
          (c) =>
            c.kind[0] === 'Cast_spell' &&
            c.kind[1].target !== null &&
            c.kind[1].target[0] === 'Player' &&
            c.kind[1].target[1] === targetSeat,
        );
        if (matches.length > 0) {
          selectMatchingChoice(matches);
        }
        return;
      }
      if (pendingArrow !== null) {
        sendCommand(cmd.addTargetArrow(pendingArrow.source, ['Player', targetSeat]));
        setPendingArrow(null);
      }
    },
    [isRulesActive, pendingCardChoices, rulesLegalTargets, selectMatchingChoice, pendingArrow, sendCommand],
  );

  const handlePickTargetStackItem = useCallback(
    (targetStackId: number) => {
      if (!isRulesActive || !pendingCardChoices || !rulesLegalTargets) return;
      const matches = pendingCardChoices.choices.filter(
        (c) =>
          c.kind[0] === 'Cast_spell' &&
          c.kind[1].target !== null &&
          c.kind[1].target[0] === 'Stack_item' &&
          c.kind[1].target[1] === targetStackId,
      );
      if (matches.length > 0) {
        selectMatchingChoice(matches);
      }
    },
    [isRulesActive, pendingCardChoices, rulesLegalTargets, selectMatchingChoice],
  );

  const handleOpenContextMenu = useCallback((e: React.MouseEvent, target: ContextMenuTarget) => {
    setContextMenu({ x: e.clientX, y: e.clientY, target });
  }, []);

  const handleOpenPile = useCallback((seat: Seat, pile: 'graveyard' | 'exile' | 'command') => {
    setOpenPile({ seat, pile });
  }, []);

  const handleStartArrow = useCallback((source: ArrowSource, label: string) => {
    setPendingArrow({ source, label });
  }, []);

  const handleMassTap = useCallback(() => {
    if (!stressCtrlRef.current) return;
    tableStore.applyServerView(stressCtrlRef.current.triggerMassTap());
  }, []);

  if (!joinedRoom) {
    return (
      <div className="lobby-wrap">
        <form
          className="lobby-card"
          onSubmit={(e) => {
            e.preventDefault();
            const queued = Object.entries(lobbyBots)
              .filter(([slotStr]) => {
                const slot = parseInt(slotStr, 10);
                return slot < maxSeatsInput && (joinAsSpectator || slot > 0);
              })
              .sort(([a], [b]) => parseInt(a, 10) - parseInt(b, 10))
              .map(([, cfg]) => cfg);
            pendingLobbyBotsRef.current = queued;
            pendingDesiredRulesModeRef.current =
              selectedTableMode === 'Rules_enforced' ? ['Rules_enforced'] : null;
            connectToRoom(roomInput, nameInput, maxSeatsInput, joinAsSpectator);
          }}
        >
          <div className="lobby-head-row">
            <div className="lobby-brand-mark">
              <QuadrilleEmblem size={18} />
              <span>QUADRILLE TABLE</span>
            </div>
            <ThemeToggle theme={ui.theme} />
          </div>
          <h1>Commander Virtual Tabletop</h1>
          <p className="lobby-sub">
            2.5D spring-physics Commander arena in your browser. Open a room link to join your table — no install required.
          </p>

          <div className="form-field">
            <label>Table Mode</label>
            <div className="table-mode-pill" role="group" aria-label="Select table mode">
              <button
                type="button"
                className={selectedTableMode === 'Rules_enforced' ? 'is-selected' : ''}
                onClick={() => {
                  setSelectedTableMode('Rules_enforced');
                  setMaxSeatsInput((prev) => Math.max(2, Math.min(4, prev)));
                }}
              >
                <span>Rules-Enforced (CR Engine)</span>
                <span className="mode-rec-tag">REC</span>
              </button>
              <button
                type="button"
                className={selectedTableMode === 'Manual' ? 'is-selected' : ''}
                onClick={() => setSelectedTableMode('Manual')}
              >
                <span>Manual Sandbox</span>
              </button>
            </div>
            <div className="table-mode-caption">
              {selectedTableMode === 'Rules_enforced'
                ? 'Full rules engine: legal timing, stack priority, combat prompts & Arena-style smart auto-pass.'
                : 'Freeform tabletop: drag any card anywhere, manually adjust life, steps & stack.'}
            </div>
          </div>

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
              <label>
                Table Size{' '}
                {selectedTableMode === 'Rules_enforced'
                  ? '(2–4 Players · CR Commander)'
                  : '(new rooms)'}
              </label>
              <select
                value={
                  selectedTableMode === 'Rules_enforced'
                    ? Math.max(2, Math.min(4, maxSeatsInput))
                    : maxSeatsInput
                }
                onChange={(e) => setMaxSeatsInput(parseInt(e.target.value, 10))}
              >
                {(selectedTableMode === 'Rules_enforced' ? [2, 3, 4] : [2, 3, 4, 5, 6]).map(
                  (n) => (
                    <option key={n} value={n}>
                      {n} Players
                    </option>
                  ),
                )}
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

          <div className="lobby-seats-box">
            <div className="lobby-seats-title">Seats ({maxSeatsInput})</div>
            {Array.from({ length: maxSeatsInput }, (_, idx) => {
              const isYouSlot = !joinAsSpectator && idx === 0;
              const queuedBot = lobbyBots[idx];
              return (
                <div key={idx} className="lobby-seat-row">
                  <span className="lobby-seat-label">Seat {idx + 1}</span>
                  {isYouSlot ? (
                    <span className="lobby-seat-you">{nameInput.trim() || 'You'}</span>
                  ) : queuedBot ? (
                    <div className="lobby-seat-bot">
                      <span>
                        <strong>{queuedBot.name || queuedBot.deckLabel}</strong>{' '}
                        <span className="lobby-seat-meta">
                          ({queuedBot.persona} · {queuedBot.engine === 'Sparky_llm' ? 'Sparky' : 'Heuristic'})
                        </span>
                      </span>
                      <button
                        type="button"
                        className="bot-ctrl-btn danger"
                        onClick={() =>
                          setLobbyBots((prev) => {
                            const next = { ...prev };
                            delete next[idx];
                            return next;
                          })
                        }
                      >
                        ✕
                      </button>
                    </div>
                  ) : (
                    <div className="lobby-seat-empty">
                      <span>Open seat</span>
                      <button
                        type="button"
                        onClick={() => setAddBotModalTarget({ mode: 'lobby', slotIndex: idx })}
                      >
                        + Add Bot
                      </button>
                    </div>
                  )}
                </div>
              );
            })}
          </div>

          <button type="submit" className="primary" style={{ width: '100%', padding: '10px 14px' }}>
            Join Table
          </button>
          <div className="stress-launch-row">
            <button
              type="button"
              className="stress-launch-link"
              onClick={startStressMode}
              title="Offline benchmark: 6 players × 40 permanents = 240 objects + live FPS HUD (?stress=6p)"
            >
              Offline 6-player stress test
            </button>
          </div>
        </form>
        {addBotModalTarget?.mode === 'lobby' && (
          <AddBotModal
            seatLabel={`Seat ${addBotModalTarget.slotIndex + 1}`}
            presets={botPresets}
            sparkyDefaultHost={sparkyDefaultHost}
            onClose={() => setAddBotModalTarget(null)}
            onAdd={(cfg) => {
              setLobbyBots((prev) => ({ ...prev, [addBotModalTarget.slotIndex]: cfg }));
              setAddBotModalTarget(null);
            }}
          />
        )}
      </div>
    );
  }

  const pendingPickMode =
    rulesLegalTargets !== null
      ? 'rules-target'
      : pendingAttachSource !== null
        ? 'attach'
        : pendingArrow !== null
          ? 'arrow'
          : 'none';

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

  const botBySeat = new Map<Seat, BotSeatInfo>(botSeats.map((b) => [b.seat, b]));
  const canManageBots = !ui.stressMode && (mySeat !== null || !hasHumanPlayers);
  const emptySeatCount =
    view && !ui.stressMode && !isRulesLocked
      ? isRulesLobby && rulesState
        ? Math.max(0, Math.min(4, maxSeats) - rulesState.seats_readiness.length)
        : Math.max(0, maxSeats - view.players.length)
      : 0;
  const totalOpponentSlots = opponents.length + emptySeatCount;

  return (
    <div className="table-shell">
      <header className="topbar">
        <div className="brand-pill">
          <span className={`status-dot ${connected ? 'connected' : 'disconnected'}`} />
          <QuadrilleEmblem size={15} />
          <span>QUADRILLE</span>
        </div>
        <span className="room-badge">{joinedRoom}</span>
        {!ui.stressMode && (
          isRulesEnforced ? (
            <span
              className="mode-pill-badge cr"
              title="Rules-Enforced CR Engine mode active"
            >
              CR RULES
            </span>
          ) : (
            canManageBots && (!rulesState || rulesState.phase[0] === 'Lobby') && (
              <button
                type="button"
                className="mode-switch-btn"
                onClick={() => sendSetRulesMode(['Rules_enforced'])}
                title="Switch this room to Rules-Enforced CR Engine mode"
              >
                Switch to CR Rules
              </button>
            )
          )
        )}
        {!ui.stressMode && (
          <button
            onClick={() => {
              navigator.clipboard?.writeText(window.location.href);
              showToast('Invite link copied to clipboard!');
            }}
          >
            Copy Invite
          </button>
        )}

        {mySeat !== null && !isRulesLocked && (
          <div className="topbar-group">
            {!ui.stressMode && (
              <>
                <button className="primary" onClick={() => setShowDeckImport(true)}>
                  Import Deck
                </button>
                <button
                  onClick={() => setShowRefineWorkbench(true)}
                  title="Multi-stage deck refinement, Monte Carlo goldfish, Fourtop pod & bracket targeting"
                >
                  Refine Deck
                </button>
              </>
            )}
            {myDeckBracket && !ui.stressMode && (
              <button
                type="button"
                className={`bracket-badge bracket-badge-btn b${myDeckBracket.estimated_bracket}`}
                onClick={() => setShowDeckImport(true)}
                title={`${myDeckBracket.summary} — click to view breakdown or re-import`}
              >
                {myDeckBracket.short_label} {myDeckBracket.tier_name}
              </button>
            )}
            {!isRulesLobby && (
              <>
                <button onClick={() => setShowTokenCreator(true)}>+ Token</button>
                <button
                  onClick={() => {
                    sfx.tap(false);
                    sendCommand(cmd.untapAll(mySeat));
                  }}
                  title="Shortcut: U"
                >
                  Untap All
                </button>
                <button
                  onClick={() => {
                    sfx.draw();
                    sendCommand(cmd.draw(mySeat, 1));
                  }}
                  title="Shortcut: D"
                >
                  Draw
                </button>
                <button onClick={() => sendCommand(cmd.rollDie(20))}>d20</button>
                <button onClick={() => sendCommand(cmd.flipCoin())}>Coin</button>
                <button
                  disabled={!canUndo}
                  onClick={() => {
                    sfx.undo();
                    sendCommand(cmd.undo());
                  }}
                  title="Shortcut: Z / Ctrl+Z"
                >
                  Undo
                </button>
              </>
            )}
            {view && view.arrows.length > 0 && (
              <button onClick={() => sendCommand(cmd.clearArrows())}>Clear Arrows</button>
            )}
          </div>
        )}

        <div className="topbar-spacer" />

        <div className="topbar-group">
          {view && canManageBots && !isRulesLocked && emptySeatCount > 0 && (
            <button
              className="bot-add-topbar"
              disabled={addingBot}
              onClick={() =>
                setAddBotModalTarget({ mode: 'table', seatNumber: view.players.length + 1 })
              }
            >
              + Add Bot ({emptySeatCount} open)
            </button>
          )}
          {viewer && (
            <span className="room-badge">
              {viewer[0] === 'Spectator' ? 'Spectator' : `Seat ${viewer[1] + 1}`}
            </span>
          )}
          <ThemeToggle theme={ui.theme} />
          <button
            className={sfxEnabled ? 'active-chip' : ''}
            onClick={() => sfx.toggle()}
            title="Toggle Web Audio SFX (M)"
          >
            {sfxEnabled ? '🔊 SFX' : '🔇 Muted'}
          </button>
          <button
            className={ui.chatDrawerOpen ? 'active-chip' : ''}
            onClick={() => tableStore.setChatDrawerOpen(!ui.chatDrawerOpen)}
            title="Toggle Log & Chat panel"
          >
            Log/Chat
          </button>
          <button onClick={() => setShowCheatSheet(true)} title="Keyboard shortcuts (?)">
            ? Keys
          </button>
        </div>
      </header>

      {ui.stressMode && (
        <StressHud
          totalObjects={totalBattlefieldObjects}
          onMassTap={handleMassTap}
          onExit={exitStressMode}
        />
      )}

      {view && view.alerts.length > 0 && view.alerts.join('|') !== dismissedAlertsKey && (
        <div className="alert-banner">
          <span>
            <strong>Table Check (non-blocking):</strong> {view.alerts.join(' · ')}
          </span>
          <button onClick={() => setDismissedAlertsKey(view.alerts.join('|'))}>Dismiss</button>
        </div>
      )}

      {(pendingPickMode === 'attach' || pendingPickMode === 'arrow') && (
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
            <div style={{ padding: 32, color: 'var(--ink-muted)' }}>
              Connecting to room {joinedRoom}…
            </div>
          ) : isRulesLobby && rulesState ? (
            <RulesLobbyPanel
              rulesState={rulesState}
              maxSeats={maxSeats}
              mySeat={mySeat}
              presets={botPresets}
              canManageBots={canManageBots}
              addingBot={addingBot}
              onLoadPresetDeck={sendLoadPresetDeck}
              onOpenDeckImport={() => setShowDeckImport(true)}
              onAddBotSeat={(seatNumber) =>
                setAddBotModalTarget({ mode: 'table', seatNumber })
              }
              onRemoveBot={
                canManageBots ? (seat) => sendControlBot(seat, ['Remove']) : undefined
              }
              onFillBotsAndStart={sendFillBotsAndStartRules}
              onStartRulesGame={() => sendStartRulesGame(null)}
              onSwitchToManual={() => sendSetRulesMode(['Manual'])}
              onSetMaxSeats={canManageBots ? sendSetMaxSeats : undefined}
              compileState={compileState}
              onCompileMissing={handleCompileMissing}
            />
          ) : (
            <>
              {isRulesFinished && rulesState?.phase[0] === 'Finished' && (
                <GameOverBanner
                  winner={rulesState.phase[1].winner}
                  reason={rulesState.phase[1].reason}
                  players={view.players}
                  mySeat={mySeat}
                  onReturnToLobby={
                    canManageBots ? () => sendSetRulesMode(['Rules_enforced']) : undefined
                  }
                  onSwitchToManual={
                    canManageBots ? () => sendSetRulesMode(['Manual']) : undefined
                  }
                />
              )}

              {totalOpponentSlots > 0 && (
                <div className={`opponents-grid count-${Math.min(5, totalOpponentSlots)}`}>
                  {opponents.map((opp) => (
                    <PlayerArea
                      key={opp.seat}
                      player={opp}
                      allPlayers={view.players}
                      catalog={catalog}
                      botInfo={botBySeat.get(opp.seat)}
                      isSelf={false}
                      isActiveTurn={view.active_player === opp.seat}
                      hasPriority={
                        isRulesActive
                          ? rulesState?.awaiting_seat === opp.seat
                          : view.priority === opp.seat
                      }
                      mySeat={mySeat}
                      isRulesActive={isRulesLocked}
                      rulesPlayerMeta={rulesPlayerMetaBySeat.get(opp.seat)}
                      attackingIds={isRulesLocked ? attackingIds : undefined}
                      blockingIds={isRulesLocked ? blockingIds : undefined}
                      legalTargetObjectIds={rulesLegalTargets?.legalObjectIds}
                      selectedTargetObjectId={rulesSelectedTarget.selectedObjectId}
                      isLegalTargetPlayer={Boolean(rulesLegalTargets?.legalSeats.has(opp.seat))}
                      isSelectedTargetPlayer={rulesSelectedTarget.selectedSeat === opp.seat}
                      pendingPickMode={pendingPickMode}
                      onCommand={sendCommand}
                      canControlBot={canManageBots}
                      onControlBot={canManageBots ? sendControlBot : undefined}
                      onOpenContextMenu={handleOpenContextMenu}
                      onOpenPile={handleOpenPile}
                      onOpenPlayerDetails={setDetailsSeat}
                      onPickTargetObject={handlePickTargetObject}
                      onPickTargetPlayer={handlePickTargetPlayer}
                    />
                  ))}
                  {!isRulesLocked &&
                    Array.from({ length: emptySeatCount }, (_, idx) => {
                      const seatNum = view.players.length + idx + 1;
                      return (
                        <div key={`empty-${seatNum}`} className="empty-seat-card">
                          <div className="empty-seat-title">Seat {seatNum} — Open Seat</div>
                          <p className="empty-seat-sub">
                            {canManageBots
                              ? 'Invite a friend with the room link, or seat an AI Commander bot powered by Fourtop.'
                              : 'Invite a friend with the room link.'}
                          </p>
                          {canManageBots && (
                            <button
                              className="primary"
                              disabled={addingBot}
                              onClick={() =>
                                setAddBotModalTarget({ mode: 'table', seatNumber: seatNum })
                              }
                            >
                              {addingBot ? 'Seating Bot…' : '+ Add Bot'}
                            </button>
                          )}
                        </div>
                      );
                    })}
                </div>
              )}

              <TurnSkeletonBar
                view={view}
                catalog={catalog}
                mySeat={mySeat}
                selfPlayer={selfPlayer}
                rulesState={rulesState}
                onRulesAction={sendRulesAction}
                onSetStandingYield={sendSetStandingYield}
                onSetHoldPriority={sendSetHoldPriority}
                legalTargetStackIds={rulesLegalTargets?.legalStackIds}
                selectedTargetStackId={rulesSelectedTarget.selectedStackId}
                onPickTargetStackItem={handlePickTargetStackItem}
                onCommand={sendCommand}
                onOpenStackModal={() => setShowStackModal(true)}
                onOpenContextMenu={handleOpenContextMenu}
                onStartArrow={handleStartArrow}
              />

              {selfPlayer && (
                <div className="self-area-wrap">
                  <div className="self-board-slot">
                    <PlayerArea
                      player={selfPlayer}
                      allPlayers={view.players}
                      catalog={catalog}
                      isSelf={true}
                      isActiveTurn={view.active_player === selfPlayer.seat}
                      hasPriority={
                        isRulesActive
                          ? rulesState?.awaiting_seat === selfPlayer.seat
                          : view.priority === selfPlayer.seat
                      }
                      mySeat={mySeat}
                      isRulesActive={isRulesLocked}
                      rulesPlayerMeta={rulesPlayerMetaBySeat.get(selfPlayer.seat)}
                      playableCardIds={isRulesActive ? playableCardSet : undefined}
                      playableCardLabels={isRulesActive ? playableCardLabels : undefined}
                      attackingIds={isRulesLocked ? attackingIds : undefined}
                      blockingIds={isRulesLocked ? blockingIds : undefined}
                      legalTargetObjectIds={rulesLegalTargets?.legalObjectIds}
                      selectedTargetObjectId={rulesSelectedTarget.selectedObjectId}
                      isLegalTargetPlayer={Boolean(
                        rulesLegalTargets?.legalSeats.has(selfPlayer.seat),
                      )}
                      isSelectedTargetPlayer={rulesSelectedTarget.selectedSeat === selfPlayer.seat}
                      onRulesCardClick={handleRulesCardClick}
                      pendingPickMode={pendingPickMode}
                      onCommand={sendCommand}
                      onOpenContextMenu={handleOpenContextMenu}
                      onOpenPile={handleOpenPile}
                      onOpenPlayerDetails={setDetailsSeat}
                      onPickTargetObject={handlePickTargetObject}
                      onPickTargetPlayer={handlePickTargetPlayer}
                    />
                  </div>

                  {isRulesActive && pendingCardChoices && (
                    <TargetPickerOverlay
                      cardName={pendingCardChoices.cardName}
                      choices={pendingCardChoices.choices}
                      selectedIndex={pendingCardChoices.selectedIndex}
                      view={view}
                      catalog={catalog}
                      mySeat={mySeat}
                      onSelectIndex={handleSelectPendingChoiceIndex}
                      onConfirm={handleConfirmPendingChoice}
                      onCancel={() => setPendingCardChoices(null)}
                    />
                  )}

                  {isRulesActive && externalPriorityChoices.length > 0 && !pendingCardChoices && (
                    <ExternalPlaysBar
                      choices={externalPriorityChoices}
                      onTriggerCardChoices={(cardId, cardName, items) => {
                        if (needsTargetOrChoiceConfirmation(items)) {
                          setPendingCardChoices({
                            cardId,
                            cardName,
                            choices: items,
                            selectedIndex: null,
                          });
                        } else if (items.length === 1) {
                          if (items[0].kind[0] === 'Play_land') sfx.drop();
                          else sfx.cast();
                          sendRulesAction(['Choose_legal_index', { index: items[0].index }]);
                        }
                      }}
                    />
                  )}

                  {isRulesActive && rulesState?.pending_prompt && (
                    <RulesPromptOverlay
                      prompt={rulesState.pending_prompt}
                      view={view}
                      viewVersion={choicePromptEpoch}
                      catalog={catalog}
                      onRulesAction={sendRulesAction}
                    />
                  )}

                  <HandArc
                    player={selfPlayer}
                    catalog={catalog}
                    castableIds={isRulesActive ? playableCardSet : castableSet}
                    mySeat={mySeat}
                    isRulesActive={isRulesLocked}
                    isMyPriority={
                      isRulesActive && rulesState?.pending_prompt?.[0] === 'Priority'
                    }
                    playableCardLabels={isRulesActive ? playableCardLabels : undefined}
                    onRulesCardClick={handleRulesCardClick}
                    onCommand={sendCommand}
                    onOpenContextMenu={handleOpenContextMenu}
                    onOpenLibraryModal={() => setShowLibraryModal(true)}
                  />
                </div>
              )}

              {/* Phase 5 Click-to-Focus Opponent Inspection Overlay */}
              {focusedOpponent && (
                <OpponentFocusDrawer
                  opponent={focusedOpponent}
                  allPlayers={view.players}
                  catalog={catalog}
                  mySeat={mySeat}
                  isRulesActive={isRulesLocked}
                  attackingIds={isRulesLocked ? attackingIds : undefined}
                  blockingIds={isRulesLocked ? blockingIds : undefined}
                  legalTargetObjectIds={rulesLegalTargets?.legalObjectIds}
                  selectedTargetObjectId={rulesSelectedTarget.selectedObjectId}
                  pendingPickMode={pendingPickMode}
                  onCommand={sendCommand}
                  onOpenContextMenu={handleOpenContextMenu}
                  onOpenPile={handleOpenPile}
                  onOpenPlayerDetails={setDetailsSeat}
                  onPickTargetObject={handlePickTargetObject}
                />
              )}
            </>
          )}
        </div>

        {ui.chatDrawerOpen && <ChatLogPanel mySeat={mySeat} onCommand={sendCommand} />}
      </div>

      {/* Single lightweight <canvas> VFX overlay (luminous targeting beams + particles, sleeps at idle) */}
      {view && <VfxCanvas arrows={view.arrows} version={version} focusKey={ui.focusedOpponentSeat} />}

      {/* Isolated 2.5D velocity-tilted drag ghost & hover zoom */}
      <DragGhost />
      <CardZoom />

      {contextMenu && view && (
        <ContextMenu
          x={contextMenu.x}
          y={contextMenu.y}
          target={contextMenu.target}
          mySeat={mySeat}
          isRulesActive={isRulesLocked}
          playableCardIds={isRulesActive ? playableCardSet : undefined}
          onRulesCardClick={handleRulesCardClick}
          players={view.players}
          catalog={catalog}
          onClose={() => setContextMenu(null)}
          onCommand={sendCommand}
          onStartAttach={(oid) => setPendingAttachSource(oid)}
          onStartArrow={handleStartArrow}
          onOpenLibraryLook={() => setShowLibraryModal(true)}
        />
      )}

      {showDeckImport && (
        <DeckImportModal
          onClose={() => setShowDeckImport(false)}
          onImport={handleImportDeck}
          importStatus={importStatus}
          compileState={compileState}
          onCompileMissing={handleCompileMissing}
          compileDisabledReason={isRulesLocked ? 'Unavailable while a CR game is in progress' : null}
        />
      )}

      {showRefineWorkbench && (
        <RefineWorkbenchModal
          onClose={() => setShowRefineWorkbench(false)}
          presets={botPresets}
          sparkyDefaultHost={sparkyDefaultHost}
          onLoadDeckIntoSeat={
            mySeat !== null && !isRulesLocked
              ? (deckText) => handleImportDeck(deckText, true)
              : undefined
          }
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
          catalog={catalog}
          mySeat={mySeat}
          isRulesActive={isRulesLocked}
          playableCardIds={isRulesActive ? playableCardSet : undefined}
          onRulesCardClick={handleRulesCardClick}
          onClose={() => setOpenPile(null)}
          onCommand={sendCommand}
        />
      )}

      {view?.library_view && showLibraryModal && (
        <LibraryViewerModal
          libraryView={view.library_view}
          onClose={() => setShowLibraryModal(false)}
          onCommand={sendCommand}
        />
      )}

      {detailsPlayer && view && (
        <PlayerDetailsModal
          player={detailsPlayer}
          allPlayers={view.players}
          catalog={catalog}
          canEdit={mySeat !== null && !isRulesLocked}
          onClose={() => setDetailsSeat(null)}
          onCommand={sendCommand}
        />
      )}

      {showCheatSheet && <CheatSheetModal onClose={() => setShowCheatSheet(false)} />}

      {addBotModalTarget?.mode === 'table' && canManageBots && (
        <AddBotModal
          seatLabel={`Seat ${addBotModalTarget.seatNumber}`}
          presets={botPresets}
          sparkyDefaultHost={sparkyDefaultHost}
          submitting={addingBot}
          onClose={() => setAddBotModalTarget(null)}
          onAdd={(cfg) => {
            sendAddBot(cfg);
            setAddBotModalTarget(null);
          }}
        />
      )}

      {toast && <div className="toast-bar">{toast}</div>}
    </div>
  );
};
