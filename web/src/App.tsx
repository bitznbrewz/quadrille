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
  isPreparedCast,
  needsTargetOrChoiceConfirmation,
  rulesPlayLabels,
  viewerSeat,
} from './protocol';
import {
  AtelierTheme,
  TableLayoutMode,
  tableStore,
  useLogEntries,
  useTableUi,
  useTableView,
} from './store/tableStore';
import { sfx } from './engine/sfx';
import { boardTargetCount, getOpponentBoards } from './engine/compactLayout';
import type { StressController } from './engine/stressFixture';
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
import {
  ExternalPlaysBar,
  GameOverBanner,
  RulesLobbyPanel,
  RulesPromptOverlay,
  TargetPickerOverlay,
} from './components/RulesOverlay';
import {
  CompactFloatingPriority,
  CompactPhasePopover,
  CompactStackSheet,
  TurnSkeletonBar,
} from './components/TurnSkeletonBar';
import { ArenaTable, boardPreference } from './arena/ArenaTable';
import { usePaymentChannel } from './arena/usePaymentChannel';
import { VfxCanvas } from './components/VfxCanvas';

const StressHud = React.lazy(() =>
  import('./components/StressHud').then(({ StressHud }) => ({ default: StressHud })),
);
const RefineWorkbenchModal = React.lazy(() =>
  import('./components/RefineWorkbenchModal').then(({ RefineWorkbenchModal }) => ({
    default: RefineWorkbenchModal,
  })),
);

const PILE_NAMES = {
  graveyard: 'Graveyard',
  exile: 'Exile',
  command: 'Command Zone',
  battlefield: 'Battlefield',
} as const;

type PileName = keyof typeof PILE_NAMES;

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

const RETRY_MS = 1_500;
const MAX_HIDDEN_RETRY_MS = 24_000;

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
  onClose?: () => void;
}> = React.memo(({ mySeat, onCommand, onClose }) => {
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
        {onClose && (
          <button
            type="button"
            className="side-close-btn"
            onClick={onClose}
            aria-label="Close log and chat"
            title="Close Log & Chat"
          >
            ✕
          </button>
        )}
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
  const [receivedRules, setRulesState] = useState<RulesStateView | null>(null);
  const [submitted, setSubmitted] = useState<{ seq: number; decisionId: number } | null>(null);
  // Hide the submitted prompt until a new decision or a matching rejection.
  // Chat and other room updates can repeat the same decision in the meantime.
  const rulesState = useMemo(() =>
    receivedRules && submitted && receivedRules.decision_id === submitted.decisionId
      ? { ...receivedRules, pending_prompt: null, playable_card_ids: [], playable_library_top_id: null }
      : receivedRules,
  [receivedRules, submitted]);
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
  const [pendingStartSeq, setPendingStartSeq] = useState<number | null>(null);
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
  const [upgradeRequestingTarget, setUpgradeRequestingTarget] = useState<Seat | 'self' | null>(null);
  const upgradeSeqRef = useRef<number | null>(null);
  const upgradeTargetSeatRef = useRef<Seat | null>(null);
  const importSeqRef = useRef<number | null>(null);
  const [myDeckBracket, setMyDeckBracket] = useState<DeckBracketSummary | null>(null);
  const [showTokenCreator, setShowTokenCreator] = useState(false);
  const [showStackModal, setShowStackModal] = useState(false);
  const [showCheatSheet, setShowCheatSheet] = useState(false);
  const [openPile, setOpenPile] = useState<{ seat: Seat; pile: PileName } | null>(null);
  const [detailsSeat, setDetailsSeat] = useState<Seat | null>(null);
  const [showLibraryModal, setShowLibraryModal] = useState(true);

  const [pendingAttachSource, setPendingAttachSource] = useState<number | null>(null);
  const [pendingArrow, setPendingArrow] = useState<{ source: ArrowSource; label: string } | null>(null);

  const [pinnedOpponentSeat, setPinnedOpponentSeat] = useState<Seat | null>(null);
  const [oppSwitcherOpen, setOppSwitcherOpen] = useState(false);
  const [compactMenuOpen, setCompactMenuOpen] = useState(false);
  const [phasePopoverOpen, setPhasePopoverOpen] = useState(false);
  const [stackSheetOpen, setStackSheetOpen] = useState(false);
  const oppSwipeStartRef = useRef<{ x: number; y: number } | null>(null);

  const [dismissedAlertsKey, setDismissedAlertsKey] = useState<string>('');
  const [dismissedRecoveryKey, setDismissedRecoveryKey] = useState<string>('');
  const [toast, setToast] = useState<string | null>(null);

  const wsRef = useRef<WebSocket | null>(null);
  const stressCtrlRef = useRef<StressController | null>(null);
  const pendingStressLaunch = useRef<symbol | null>(null);
  const seqRef = useRef(1);
  const cancelReconnectRef = useRef<(() => void) | null>(null);
  const keepaliveTimerRef = useRef<number | null>(null);
  const pendingLobbyBotsRef = useRef<QueuedBotConfig[]>([]);
  const pendingAddBotRef = useRef<{ seq: number; prevBotCount: number } | null>(null);
  const botSeatsCountRef = useRef(0);
  const pendingDesiredRulesModeRef = useRef<RulesMode | null>(null);
  const pendingInitModeSeqRef = useRef<number | null>(null);
  const compileSeqRef = useRef<number | null>(null);
  const compileTargetSeatRef = useRef<Seat | null>(null);
  const rulesStateRef = useRef<RulesStateView | null>(null);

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

  const resetUpgradeState = useCallback(() => {
    upgradeSeqRef.current = null;
    upgradeTargetSeatRef.current = null;
    setUpgradeRequestingTarget(null);
  }, []);

  const stopNetwork = useCallback(() => {
    cancelReconnectRef.current?.();
    if (keepaliveTimerRef.current !== null) {
      clearInterval(keepaliveTimerRef.current);
      keepaliveTimerRef.current = null;
    }
    pendingInitModeSeqRef.current = null;
    importSeqRef.current = null;
    setPendingStartSeq(null);
    resetCompileState();
    resetUpgradeState();
    if (wsRef.current) {
      const ws = wsRef.current;
      wsRef.current = null;
      ws.close();
    }
  }, [resetCompileState, resetUpgradeState]);

  const sendMsg = useCallback((msg: ClientMsg) => {
    const ws = wsRef.current;
    if (ws && ws.readyState === WebSocket.OPEN) {
      ws.send(JSON.stringify(msg));
    }
  }, []);

  const { previewPayment, handlePaymentReply, resetPayments } =
    usePaymentChannel(seqRef, rulesStateRef, sendMsg);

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

  const startStressMode = useCallback(async () => {
    if (pendingStressLaunch.current || stressCtrlRef.current) return;
    const launch = Symbol();
    pendingStressLaunch.current = launch;
    const fixture = await import('./engine/stressFixture').catch(() => null);
    if (pendingStressLaunch.current !== launch) return;
    pendingStressLaunch.current = null;
    if (!fixture) {
      showToast('Could not load the stress test. Refresh the page and try again.');
      return;
    }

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
    const ctrl = fixture.createStressController();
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
    pendingStressLaunch.current = null;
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

  const sendResetToRulesLobby = useCallback(() => {
    const seq = seqRef.current++;
    sendMsg(['Reset_to_rules_lobby', { seq }]);
  }, [sendMsg]);

  const startNewRoom = useCallback(() => {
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
    setDismissedRecoveryKey('');
    resetCompileState();
    setJoinedRoom(null);
    setConnected(false);
    setRoomInput(randomRoomCode());
    const url = new URL(window.location.href);
    url.searchParams.delete('room');
    window.history.replaceState({}, '', url.toString());
  }, [stopNetwork, resetCompileState]);

  const sendLoadPresetDeck = useCallback(
    (preset_id: string) => {
      resetCompileState();
      if (upgradeTargetSeatRef.current === null) {
        resetUpgradeState();
      }
      const seq = seqRef.current++;
      importSeqRef.current = seq;
      setImportStatus((prev) => ({ ...prev, loading: true }));
      sendMsg(['Load_preset_deck', { seq, preset_id }]);
    },
    [sendMsg, resetCompileState, resetUpgradeState],
  );

  const startRulesGame = useCallback(
    (engine?: BotEngine) => {
      if (wsRef.current?.readyState !== WebSocket.OPEN) return;
      const seq = seqRef.current++;
      setPendingStartSeq(seq);
      sendMsg(engine ? ['Fill_bots_and_start_rules', { seq, engine }] : ['Start_rules_game', { seq, seed: null }]);
    },
    [sendMsg],
  );

  const sendRulesAction = useCallback(
    (action: RulesAction) => {
      const decisionId = rulesState?.decision_id;
      if (decisionId == null || !rulesState?.pending_prompt
        || decisionId !== rulesStateRef.current?.decision_id
        || wsRef.current?.readyState !== WebSocket.OPEN) return;
      const seq = seqRef.current++;
      setPendingCardChoices(null);
      setSubmitted({ seq, decisionId });
      sendMsg(['Rules_action', { seq, decision_id: decisionId, action }]);
    },
    [rulesState?.decision_id, rulesState?.pending_prompt, sendMsg],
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

  // Every connection starts without a seat. A reconnect may join as a
  // spectator, even in the same room, so discard the previous projection.
  const clearViewer = useCallback(() => {
    resetPayments();
    tableStore.resetSession();
    rulesStateRef.current = null;
    setSubmitted(null);
    setRulesState(null);
    setPendingCardChoices(null);
    setContextMenu(null);
    setOpenPile(null);
    setPendingAttachSource(null);
    setPendingArrow(null);
    setToast(null);
  }, [resetPayments]);

  const connectToRoom = useCallback(
    (roomCode: string, displayName: string, maxSeats: number, asSpectator: boolean) => {
      pendingStressLaunch.current = null;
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
      clearViewer();
      setAddingBot(false);
      setHasHumanPlayers(false);
      setBotSeats([]);
      setMyDeckBracket(null);
      setImportStatus({ loading: false });
      setDismissedRecoveryKey('');
      resetCompileState();
      setJoinedRoom(cleanRoom);

      let retryMs = RETRY_MS;
      let allowOnline = true;
      const scheduleReconnect = (startedAt: number, cameOnline: boolean) => {
        // Slow failures already space out attempts. Only extend the normal
        // wait after a failed retry, and only while the page is hidden.
        const elapsed = window.performance.now() - startedAt;
        let delay = document.hidden && retryMs > RETRY_MS
          ? Math.max(RETRY_MS, retryMs - elapsed)
          : RETRY_MS;
        if (delay > RETRY_MS && cameOnline) {
          delay = RETRY_MS;
          allowOnline = false;
        }

        const retry = (online = false) => {
          // A queued timeout or wake event may outlive this retry or room.
          if (cancelReconnectRef.current !== cancel) return;
          cancel();
          // A flapping network can expedite one retry while the delay grows
          // and one at the cap. Only Welcome starts a new recovery cycle.
          if (online) allowOnline = false;
          if (retryMs < MAX_HIDDEN_RETRY_MS) {
            retryMs = Math.min(retryMs * 2, MAX_HIDDEN_RETRY_MS);
            if (retryMs === MAX_HIDDEN_RETRY_MS) allowOnline = true;
          }
          openWs();
        };
        const onOnline = () => retry(true);
        const onVisibility = () => {
          if (!document.hidden) retry();
        };
        const timer = window.setTimeout(retry, delay);
        const cancel = () => {
          cancelReconnectRef.current = null;
          window.clearTimeout(timer);
          window.removeEventListener('online', onOnline);
          document.removeEventListener('visibilitychange', onVisibility);
        };
        cancelReconnectRef.current = cancel;
        if (delay > RETRY_MS) {
          if (allowOnline) window.addEventListener('online', onOnline);
          document.addEventListener('visibilitychange', onVisibility);
        }
      };

      const openWs = () => {
        const startedAt = window.performance.now();
        const proto = window.location.protocol === 'https:' ? 'wss:' : 'ws:';
        const ws = new WebSocket(`${proto}//${window.location.host}/ws`);
        wsRef.current = ws;

        // The network may come back just before a failed upgrade closes.
        // Remember the hint for this attempt without replacing a live socket.
        let cameOnline = false;
        if (retryMs > RETRY_MS && allowOnline) {
          const onOnline = () => { cameOnline = true; };
          window.addEventListener('online', onOnline);
          cancelReconnectRef.current = () => {
            cancelReconnectRef.current = null;
            window.removeEventListener('online', onOnline);
          };
        }

        ws.onopen = () => {
          if (wsRef.current !== ws) return;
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
          if (wsRef.current !== ws) return;
          try {
            const msg = JSON.parse(ev.data) as ServerMsg;
            if (handlePaymentReply(msg)) return;
            if (msg[0] === 'Welcome') {
              const w = msg[1];
              clearViewer();
              resetUpgradeState();
              tableStore.setViewer(w.viewer);
              cancelReconnectRef.current?.();
              retryMs = RETRY_MS;
              allowOnline = true;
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
              if (rs.phase[0] !== 'Lobby') setPendingStartSeq(null);
              rulesStateRef.current = rs;
              setSubmitted(prev => prev?.decisionId === rs.decision_id ? prev : null);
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
              if (importSeqRef.current !== null && importSeqRef.current !== msg[1].seq) {
                return;
              }
              const bracket = msg[1].bracket ?? null;
              const coverage = msg[1].coverage ?? null;
              resetCompileState();
              if (upgradeTargetSeatRef.current === null) {
                resetUpgradeState();
              }
              importSeqRef.current = null;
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
            } else if (msg[0] === 'Engine_upgrade_result') {
              const r = msg[1];
              if (upgradeSeqRef.current === r.seq) {
                upgradeSeqRef.current = null;
                const jobTargetSeat = upgradeTargetSeatRef.current;
                upgradeTargetSeatRef.current = null;
                setUpgradeRequestingTarget(null);
                if (jobTargetSeat === null && r.updated_coverage) {
                  setImportStatus((prev) => ({
                    ...prev,
                    coverage: r.updated_coverage ?? prev.coverage,
                  }));
                }
                showToast(r.message);
              }
            } else if (msg[0] === 'Error') {
              const failedSeq = msg[1].seq;
              setSubmitted(prev => prev?.seq === failedSeq ? null : prev);
              setPendingStartSeq((seq) => failedSeq == null || failedSeq === seq ? null : seq);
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
                if (upgradeSeqRef.current === msg[1].seq) {
                  resetUpgradeState();
                }
                if (importSeqRef.current === msg[1].seq) {
                  importSeqRef.current = null;
                  setImportStatus((prev) => (prev.loading ? { ...prev, loading: false } : prev));
                }
              } else {
                if (pendingAddBotRef.current) {
                  pendingAddBotRef.current = null;
                  setAddingBot(false);
                }
                importSeqRef.current = null;
                setImportStatus((prev) => (prev.loading ? { ...prev, loading: false } : prev));
              }
              showToast(`Server: ${msg[1].message}`);
            }
          } catch {
            // ignore malformed frame
          }
        };

        ws.onclose = () => {
          if (wsRef.current !== ws) return;
          wsRef.current = null;
          clearViewer();
          setConnected(false);
          setPendingStartSeq(null);
          pendingAddBotRef.current = null;
          setAddingBot(false);
          importSeqRef.current = null;
          setImportStatus((prev) => (prev.loading ? { ...prev, loading: false } : prev));
          resetCompileState();
          resetUpgradeState();
          if (keepaliveTimerRef.current !== null) {
            clearInterval(keepaliveTimerRef.current);
            keepaliveTimerRef.current = null;
          }
          cancelReconnectRef.current?.();
          scheduleReconnect(startedAt, cameOnline);
        };
      };

      stopNetwork();
      openWs();
    },
    [showToast, stopNetwork, resetCompileState, resetUpgradeState, clearViewer, handlePaymentReply],
  );

  // Auto-launch ?stress=6p OR auto-rejoin ?room= with saved token
  useEffect(() => {
    if (query.stress === '6p' || query.stress === '1' || query.stress === 'true') {
      void startStressMode();
    } else if (query.room) {
      const cleanQueryRoom = sanitizeRoomCode(query.room);
      const savedToken = localStorage.getItem(tokenStorageKey(cleanQueryRoom));
      const savedName = localStorage.getItem('quadrille-table:name');
      if (savedToken && savedName) {
        connectToRoom(cleanQueryRoom, savedName, 4, false);
      }
    }
    return () => {
      pendingStressLaunch.current = null;
      stopNetwork();
    };
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, []);

  const [viewportSize, setViewportSize] = useState<{ w: number; h: number }>(() => ({
    w: typeof window !== 'undefined' ? window.innerWidth : 1440,
    h: typeof window !== 'undefined' ? window.innerHeight : 900,
  }));

  useEffect(() => {
    const onResize = () => {
      setViewportSize({ w: window.innerWidth, h: window.innerHeight });
    };
    window.addEventListener('resize', onResize);
    return () => window.removeEventListener('resize', onResize);
  }, []);

  // Dismiss any lingering hover/touch-inspect CardZoom when tapping outside a card or when turn changes
  useEffect(() => {
    const onDocPointerDown = (e: PointerEvent) => {
      if (!(e.target instanceof Element) || !e.target.closest('.card-tile, .opp-land-chip, .cmd-chip')) {
        if (tableStore.getHovered()) {
          tableStore.setHovered(null);
        }
      }
    };
    window.addEventListener('pointerdown', onDocPointerDown, true);
    return () => window.removeEventListener('pointerdown', onDocPointerDown, true);
  }, []);

  useEffect(() => {
    tableStore.setHovered(null);
  }, [view?.turn_number, view?.active_player]);

  const mySeat = viewer ? viewerSeat(viewer) : null;
  const selfPlayer = useMemo(
    () => (view && mySeat !== null ? view.players.find((p) => p.seat === mySeat) ?? null : null),
    [view, mySeat],
  );
  // Clockwise turn order starting immediately to the left of mySeat
  const allOpponents = useMemo(() => {
    if (!view) return [];
    const sorted = [...view.players].sort((a, b) => a.seat - b.seat);
    if (mySeat === null) return sorted;
    const myIdx = sorted.findIndex((p) => p.seat === mySeat);
    if (myIdx < 0) return sorted.filter((p) => p.seat !== mySeat);
    return [...sorted.slice(myIdx + 1), ...sorted.slice(0, myIdx)];
  }, [view, mySeat]);
  const castableSet = useMemo(() => new Set(view?.castable_ids ?? []), [view?.castable_ids]);

  const isRulesEnforced = rulesState?.mode[0] === 'Rules_enforced';
  const isRulesLobby = Boolean(isRulesEnforced && rulesState?.phase[0] === 'Lobby');
  const isRulesActive = Boolean(isRulesEnforced && rulesState?.phase[0] === 'Active');
  const isRulesFinished = Boolean(isRulesEnforced && rulesState?.phase[0] === 'Finished');
  const isRulesLocked = isRulesActive || isRulesFinished;
  const [classic, setClassic] = useState(() => localStorage.getItem(boardPreference) === 'classic');
  const [arenaChat, setArenaChat] = useState(false);
  const usingArena = Boolean(isRulesLocked && view?.players.length && !classic && !ui.stressMode);
  const changeBoard = (useClassic: boolean) => {
    tableStore.setHovered(null);
    setPendingCardChoices(null);
    setCompactMenuOpen(false);
    setClassic(useClassic);
    localStorage.setItem(boardPreference, useClassic ? 'classic' : 'observatory');
  };
  useEffect(() => { if (!usingArena) setArenaChat(false); }, [usingArena]);

  const playableCardSet = useMemo(
    () => new Set(rulesState?.playable_card_ids ?? []),
    [rulesState?.playable_card_ids],
  );

  const priorityChoices = useMemo<RulesLegalChoice[]>(() => {
    if (!isRulesActive || rulesState?.pending_prompt?.[0] !== 'Priority') return [];
    return rulesState.pending_prompt[1].choices;
  }, [isRulesActive, rulesState?.pending_prompt]);

  const playableCardLabels = useMemo(
    () => rulesPlayLabels(priorityChoices, selfPlayer?.battlefield ?? []),
    [priorityChoices, selfPlayer?.battlefield],
  );

  const externalPriorityChoices = useMemo<RulesLegalChoice[]>(() => {
    if (!isRulesActive || !selfPlayer || priorityChoices.length === 0) return [];
    const directIds = new Set<number>([
      ...selfPlayer.hand.map((o) => o.id),
      ...selfPlayer.command.map((o) => o.id),
      ...selfPlayer.battlefield.map((o) => o.id),
    ]);
    return priorityChoices.filter(
      (c) =>
        c.kind[0] !== 'Pass' &&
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

  // A new decision can offer the same list of indexed choices.
  useEffect(() => {
    setPendingCardChoices(null);
  }, [pendingPromptKey, rulesState?.decision_id]);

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

  const triggerCardChoices = useCallback(
    (cardId: number, cardName: string, choices: RulesLegalChoice[]) => {
      if (choices.length === 0) {
        showToast('No legal play available for that card right now.');
      } else if (needsTargetOrChoiceConfirmation(choices)) {
        setPendingCardChoices({ cardId, cardName, choices, selectedIndex: null });
      } else {
        if (choices[0].kind[0] === 'Play_land') sfx.drop();
        else sfx.cast();
        sendRulesAction(['Choose_legal_index', { index: choices[0].index }]);
      }
    },
    [sendRulesAction, showToast],
  );

  const choicesForCard = useCallback(
    (id: number) => priorityChoices.filter(c => c.kind[0] !== 'Pass' && c.kind[1].card_id === id),
    [priorityChoices],
  );

  const libraryTop = isRulesActive && view?.library_view?.seat === mySeat
    ? view.library_view.cards[0]?.card
    : undefined;
  const libraryPlay = useMemo(() => {
    // A top card can share its name with a card in hand, or have several
    // faces, targets and payments. Match the live decision by instance ID.
    const id = rulesState?.playable_library_top_id;
    if (!libraryTop || id == null || !castableSet.has(id) || !playableCardSet.has(id)) return;
    const choices = choicesForCard(id);
    if (!choices.length) return;
    const label = needsTargetOrChoiceConfirmation(choices)
      ? 'Choose play'
      : choices[0].kind[0] === 'Play_land' ? 'Play land' : 'Cast spell';
    return {
      label,
      description: choices.length === 1 ? choices[0].description : undefined,
      onPlay: () => triggerCardChoices(id, libraryTop.name, choices),
    };
  }, [libraryTop, rulesState?.playable_library_top_id, castableSet, playableCardSet,
      choicesForCard, triggerCardChoices]);

  const handleRulesCardClick = useCallback(
    (obj: VisibleObject, card: CardRef | null, isPlayable: boolean) => {
      if (!isRulesActive || !rulesState || !view) return;

      if (isPlayable) {
        const matching = choicesForCard(obj.id);
        const cardName =
          obj.prepared_spell && matching.every((c) => isPreparedCast(c.kind, obj.prepared_spell))
            ? obj.prepared_spell
            : card?.name ?? 'Spell';
        triggerCardChoices(obj.id, cardName, matching);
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
      choicesForCard,
      triggerCardChoices,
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

  // Single source of truth for responsive form-factor (drives CSS classes + layout tree)
  const formFactor = useMemo<'desktop' | 'compact-wide' | 'compact-portrait'>(() => {
    if (viewportSize.w < 720) {
      return 'compact-portrait';
    }
    if (ui.layoutMode === 'carousel') {
      return 'compact-wide';
    }
    if (ui.layoutMode === 'pod' || ui.layoutMode === 'row') {
      return 'desktop';
    }
    // Auto mode: desktop on >= 1100x760, compact-wide on inner foldable / landscape tablets
    if (viewportSize.h >= 760 && viewportSize.w >= 1100) {
      return 'desktop';
    }
    return 'compact-wide';
  }, [viewportSize.w, viewportSize.h, ui.layoutMode]);

  const isCompact = formFactor !== 'desktop';
  const { opponents, eliminatedOpponents, activeOpponent, pinnedOpponent, activeCarouselOpponent } = useMemo(
    () => getOpponentBoards(
      allOpponents,
      ui.carouselOpponentSeat,
      pinnedOpponentSeat,
      view?.active_player,
      isCompact && isRulesLocked ? rulesPlayerMetaBySeat : undefined,
    ),
    [allOpponents, ui.carouselOpponentSeat, pinnedOpponentSeat, view?.active_player, isCompact, isRulesLocked, rulesPlayerMetaBySeat],
  );

  // The desktop sidebar becomes a full-height overlay when folding or resizing.
  useEffect(() => {
    if (isCompact) tableStore.setChatDrawerOpen(false);
  }, [isCompact]);

  // Responsive hybrid layout resolution (width + height aware, with explicit user override)
  const effectiveLayout = useMemo<'pod' | 'row' | 'carousel'>(() => {
    const canUsePod = Boolean(selfPlayer && opponents.length === 3 && !ui.stressMode);
    if (isCompact) return opponents.length > 0 ? 'carousel' : 'row';
    if (ui.layoutMode === 'pod') return canUsePod ? 'pod' : 'row';
    if (ui.layoutMode === 'row') return 'row';
    if (viewportSize.w >= 1760 && viewportSize.h >= 1000 && canUsePod) {
      return 'pod';
    }
    return 'row';
  }, [isCompact, ui.layoutMode, ui.stressMode, viewportSize.w, viewportSize.h, selfPlayer, opponents.length]);

  const toggleOpponentPin = (seat: Seat) => {
    const unpin = pinnedOpponentSeat === seat;
    setPinnedOpponentSeat(unpin ? null : seat);
    tableStore.setCarouselOpponentSeat(unpin ? activeOpponent?.seat ?? seat : seat);
    setOppSwitcherOpen(false);
  };

  // Browsing is temporary. Return to the pin (or follow the active player) on the
  // next turn, including consecutive turns by the same player. Ignore mid-turn updates.
  const followSeat = pinnedOpponent?.seat ?? activeOpponent?.seat;
  useEffect(() => {
    if (!isCompact || isRulesLobby || !joinedRoom) {
      tableStore.setCarouselOpponentSeat(null);
      setPinnedOpponentSeat(null);
    } else if (followSeat !== undefined) {
      tableStore.setCarouselOpponentSeat(followSeat);
    }
  }, [isCompact, isRulesLobby, joinedRoom, followSeat, view?.turn_number, view?.active_player]);

  useEffect(() => {
    if (!pinnedOpponent || opponents.length <= 1) setPinnedOpponentSeat(null);
    if (opponents.length <= 1 || formFactor !== 'compact-portrait') setOppSwitcherOpen(false);
  }, [pinnedOpponent, opponents.length, formFactor]);

  useEffect(() => {
    if (!isCompact) {
      setOppSwitcherOpen(false);
      setCompactMenuOpen(false);
      setPhasePopoverOpen(false);
      setStackSheetOpen(false);
    }
  }, [isCompact]);

  useEffect(() => {
    if (!view || view.stack.length === 0) {
      setStackSheetOpen(false);
    }
  }, [view?.stack.length]);

  // Close the auto-opened stack sheet when the target picker is dismissed, too.
  const pickingStackTarget =
    formFactor === 'compact-portrait' && (rulesLegalTargets?.legalStackIds.size ?? 0) > 0;
  useEffect(() => {
    setStackSheetOpen(pickingStackTarget);
  }, [pickingStackTarget]);

  const handleOppSwipeStart = useCallback(
    (e: React.TouchEvent) => {
      if (!isCompact || opponents.length <= 1 || e.touches.length !== 1 || tableStore.getDrag()) {
        oppSwipeStartRef.current = null;
        return;
      }
      const t = e.touches[0];
      oppSwipeStartRef.current = { x: t.clientX, y: t.clientY };
    },
    [isCompact, opponents.length],
  );

  const handleOppSwipeEnd = useCallback(
    (e: React.TouchEvent) => {
      if (
        !isCompact ||
        opponents.length <= 1 ||
        !oppSwipeStartRef.current ||
        e.changedTouches.length !== 1 ||
        tableStore.getDrag()
      ) {
        oppSwipeStartRef.current = null;
        return;
      }
      const t = e.changedTouches[0];
      const dx = t.clientX - oppSwipeStartRef.current.x;
      const dy = t.clientY - oppSwipeStartRef.current.y;
      oppSwipeStartRef.current = null;
      if (Math.abs(dx) > 48 && Math.abs(dx) > Math.abs(dy) * 1.5 && activeCarouselOpponent) {
        const curIdx = opponents.findIndex((o) => o.seat === activeCarouselOpponent.seat);
        if (curIdx >= 0) {
          const nextIdx = dx < 0 ? (curIdx + 1) % opponents.length : (curIdx - 1 + opponents.length) % opponents.length;
          tableStore.setCarouselOpponentSeat(opponents[nextIdx].seat);
          setOppSwitcherOpen(false);
        }
      }
    },
    [isCompact, opponents, activeCarouselOpponent],
  );

  // Suggest a board once per picker. A subsequent swipe or seat selection belongs to the player.
  const suggestedTargetsRef = useRef<typeof rulesLegalTargets>(null);
  useEffect(() => {
    if (!rulesLegalTargets || effectiveLayout !== 'carousel') {
      if (suggestedTargetsRef.current && pinnedOpponent && isCompact) {
        tableStore.setCarouselOpponentSeat(pinnedOpponent.seat);
      }
      suggestedTargetsRef.current = null;
      return;
    }
    if (suggestedTargetsRef.current === rulesLegalTargets || opponents.length === 0) return;
    suggestedTargetsRef.current = rulesLegalTargets;
    if (activeCarouselOpponent && boardTargetCount(activeCarouselOpponent, rulesLegalTargets)) return;
    const firstWithTarget = opponents.find((opp) => boardTargetCount(opp, rulesLegalTargets) > 0);
    if (firstWithTarget) {
      tableStore.setCarouselOpponentSeat(firstWithTarget.seat);
    }
  }, [effectiveLayout, rulesLegalTargets, opponents, activeCarouselOpponent, pinnedOpponent, isCompact]);

  const totalBattlefieldObjects = useMemo(
    () => (view ? view.players.reduce((sum, p) => sum + p.battlefield.length, 0) : 0),
    [view],
  );

  // Keyboard shortcuts (reads hovered & selectedIds imperatively from tableStore!)
  useEffect(() => {
    if (!joinedRoom || !view || usingArena) return;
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
        setOppSwitcherOpen(false);
        setCompactMenuOpen(false);
        setPhasePopoverOpen(false);
        setStackSheetOpen(false);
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
    usingArena,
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
      if (upgradeTargetSeatRef.current === null) {
        resetUpgradeState();
      }
      setImportStatus((prev) => ({
        loading: true,
        bracket: prev.bracket,
        coverage: prev.coverage,
      }));
      const seq = seqRef.current++;
      importSeqRef.current = seq;
      sendMsg(['Import_deck', { seq, decklist_text, shuffle_and_draw_opening }]);
    },
    [sendMsg, showToast, resetCompileState, resetUpgradeState],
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

  const handleRequestEngineUpgrade = useCallback(
    (opts: { targetSeat?: Seat | null }) => {
      if (stressCtrlRef.current) {
        showToast('Engine upgrade requests require a live server room.');
        return;
      }
      if (importSeqRef.current !== null) {
        showToast('Wait for the deck load to finish before requesting an engine upgrade.');
        return;
      }
      if (upgradeSeqRef.current !== null) {
        return;
      }
      const ws = wsRef.current;
      if (!ws || ws.readyState !== WebSocket.OPEN) {
        showToast('Cannot request engine upgrade: not connected to server.');
        return;
      }
      const seq = seqRef.current++;
      const targetSeat = opts.targetSeat ?? null;
      upgradeSeqRef.current = seq;
      upgradeTargetSeatRef.current = targetSeat;
      setUpgradeRequestingTarget(targetSeat === null ? 'self' : targetSeat);
      sendMsg(['Request_engine_upgrade', { seq, target_seat: targetSeat }]);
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

  const handleOpenPile = useCallback((seat: Seat, pile: PileName) => {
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
    const rulesLobby = selectedTableMode === 'Rules_enforced';
    const SeatList = rulesLobby ? 'details' : 'div';
    const queuedBots = Object.entries(lobbyBots)
      .filter(([slot]) => Number(slot) < maxSeatsInput && (joinAsSpectator || Number(slot) > 0))
      .sort(([a], [b]) => Number(a) - Number(b))
      .map(([, config]) => config);
    return (
      <div className="lobby-wrap">
        <form
          className="lobby-card"
          onSubmit={(e) => {
            e.preventDefault();
            pendingLobbyBotsRef.current = queuedBots;
            pendingDesiredRulesModeRef.current = rulesLobby ? ['Rules_enforced'] : null;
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
                ? 'Automatic timing, priority and combat prompts. After joining, use Fill Bots & Start for random opponents.'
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
              autoFocus={!isCompact}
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

          <SeatList className="lobby-seats-box">
            {rulesLobby ? (
              <summary>
                Customize bots {queuedBots.length > 0 ? `(${queuedBots.length} selected)` : '(optional)'}
              </summary>
            ) : (
              <div className="lobby-seats-title">Seats ({maxSeatsInput})</div>
            )}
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
          </SeatList>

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
        {toast && <div className="toast-bar" role="status">{toast}</div>}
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
  const isTableActive = Boolean(view && !isRulesLobby);
  const showDesktopTopbar = !usingArena && (!isCompact || !isTableActive);
  const closeChat = () => usingArena ? setArenaChat(false) : tableStore.setChatDrawerOpen(false);
  const copyRoomLink = async () => {
    const url = new URL(window.location.pathname, window.location.origin);
    url.searchParams.set('room', joinedRoom);
    try {
      await navigator.clipboard.writeText(url.toString());
      showToast('Room link copied');
    } catch {
      showToast('Copy the room link from the address bar.');
    }
  };

  const activePlayerName = view
    ? view.players.find((p) => p.seat === view.active_player)?.name ?? '—'
    : '—';
  const currentStepShort = view
    ? ALL_STEPS.find((s) => s.key === view.step[0])?.short ?? view.step[0]
    : '';

  const alerts = (view?.alerts ?? []).filter((message) => {
    if ((!isCompact && !usingArena) || !isRulesLocked) return true;
    if (rulesState?.phase[0] === 'Finished' && message === rulesState.phase[1].reason) return false;
    return !view?.players.some((p) =>
      rulesPlayerMetaBySeat.get(p.seat)?.alive === false && message === `${p.name} is at ${p.life} life.`,
    );
  });
  const hiddenTargetCount = opponents.reduce(
    (count, o) => o === activeCarouselOpponent ? count : count + boardTargetCount(o, rulesLegalTargets),
    0,
  );
  const hiddenOppAlert = Boolean(
    view &&
      activeCarouselOpponent &&
      opponents.some((o) => {
        if (o.seat === activeCarouselOpponent.seat) return false;
        if (view.active_player === o.seat) return true;
        if (
          mySeat !== null &&
          rulesState?.combat.attackers.some(
            (a) => a.defender === mySeat && o.battlefield.some((obj) => obj.id === a.attacker),
          )
        ) {
          return true;
        }
        return false;
      }),
  );

  const hiddenOppFallbackAnchors =
    formFactor === 'compact-portrait' && !oppSwitcherOpen && activeCarouselOpponent
      ? opponents
          .filter((o) => o.seat !== activeCarouselOpponent.seat)
          .flatMap((o) => [`player:${o.seat}`, ...o.battlefield.map((obj) => `obj:${obj.id}`)])
          .join(' ')
      : undefined;

  const canSwitchToRulesEnforced =
    !ui.stressMode &&
    !isRulesEnforced &&
    canManageBots &&
    (!rulesState || rulesState.phase[0] === 'Lobby') &&
    !(
      rulesState?.recovery_notice?.kind[0] === 'Legacy_disconnected_seats' &&
      rulesState.recovery_notice.can_reset_to_rules_lobby
    );

  return (
    <div className={`table-shell ff-${formFactor}${usingArena ? ' has-arena' : ''}`}>
      {showDesktopTopbar && (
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
            canSwitchToRulesEnforced && (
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
          <button onClick={copyRoomLink}>Copy Room Link</button>
        )}

        {mySeat !== null && !isRulesLocked && (
          <div className="topbar-group">
            {!ui.stressMode && (
              <>
                <button className={isRulesLobby ? undefined : 'primary'} onClick={() => setShowDeckImport(true)}>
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

        {isRulesLocked && <button onClick={() => changeBoard(false)}>Observatory</button>}
        <div className="topbar-spacer" />

        <div className="topbar-group">
          {view && canManageBots && !isRulesEnforced && emptySeatCount > 0 && (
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
          {view && !isRulesLobby && (
            <div className="layout-mode-pills" role="group" aria-label="Table layout mode">
              {(['auto', 'pod', 'row', 'carousel'] as TableLayoutMode[]).map((mode) => (
                <button
                  key={mode}
                  type="button"
                  className={ui.layoutMode === mode ? 'active' : ''}
                  onClick={() => tableStore.setLayoutMode(mode)}
                  title={
                    mode === 'auto'
                      ? 'Auto layout (Pod on 5K, Row on laptop, Carousel on phone)'
                      : mode === 'pod'
                        ? '2×2 Pod layout (4 players clockwise)'
                        : mode === 'row'
                          ? '3-across Row layout + full-width self board'
                          : '1v1 Carousel layout (compact / phone)'
                  }
                >
                  {mode === 'auto'
                    ? 'Auto'
                    : mode === 'pod'
                      ? 'Pod'
                      : mode === 'row'
                        ? 'Row'
                        : '1v1'}
                </button>
              ))}
            </div>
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
      )}

      {ui.stressMode && (
        <React.Suspense fallback={null}>
          <StressHud
            totalObjects={totalBattlefieldObjects}
            onMassTap={handleMassTap}
            onExit={exitStressMode}
          />
        </React.Suspense>
      )}

      {(() => {
        const notice = !ui.stressMode ? rulesState?.recovery_notice ?? null : null;
        if (!notice) return null;
        const recoveryKey = `${notice.kind[0]}:${[...(notice.disconnected_seats ?? [])].sort((a, b) => a - b).join(',')}`;
        if (recoveryKey === dismissedRecoveryKey) return null;
        const canResetHere =
          canManageBots && notice.can_reset_to_rules_lobby && (mySeat === null || mySeat < 4);
        return (
          <div className="recovery-banner" role="alert">
            <div className="recovery-banner-text">
              <strong>
                {notice.kind[0] === 'Rules_replay_failed'
                  ? 'Rules Session Reset:'
                  : notice.kind[0] === 'Manual_bots_unavailable'
                    ? 'Bot Seats Offline:'
                    : 'Disconnected Seats After Restart:'}
              </strong>{' '}
              {notice.message}
            </div>
            <div className="recovery-banner-actions">
              {canResetHere && (
                <button
                  type="button"
                  className="primary"
                  onClick={sendResetToRulesLobby}
                  title="Clear disconnected seats, keep connected players, and return to Rules-Enforced Lobby"
                >
                  Return to Rules Lobby
                </button>
              )}
              <button
                type="button"
                onClick={startNewRoom}
                title="Leave this room and open a fresh room in the lobby"
              >
                Start New Room
              </button>
              <button
                type="button"
                onClick={() => setDismissedRecoveryKey(recoveryKey)}
              >
                Dismiss
              </button>
            </div>
          </div>
        );
      })()}

      {alerts.length > 0 && alerts.join('|') !== dismissedAlertsKey && (
        <div className="alert-banner">
          <span>
            <strong>Table Check (non-blocking):</strong> {alerts.join(' · ')}
          </span>
          <button onClick={() => setDismissedAlertsKey(alerts.join('|'))}>Dismiss</button>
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
        <div className={`table-main ${isTableActive && !usingArena ? 'is-table-active' : ''}`}>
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
              starting={pendingStartSeq !== null}
              deckImporting={importStatus.loading}
              onLoadPresetDeck={sendLoadPresetDeck}
              onOpenDeckImport={() => setShowDeckImport(true)}
              onAddBotSeat={(seatNumber) =>
                setAddBotModalTarget({ mode: 'table', seatNumber })
              }
              onRemoveBot={
                canManageBots ? (seat) => sendControlBot(seat, ['Remove']) : undefined
              }
              onFillBotsAndStart={startRulesGame}
              onStartRulesGame={() => startRulesGame()}
              onSwitchToManual={() => sendSetRulesMode(['Manual'])}
              onSetMaxSeats={canManageBots ? sendSetMaxSeats : undefined}
              compileState={compileState}
              onCompileMissing={handleCompileMissing}
              onRequestEngineUpgrade={handleRequestEngineUpgrade}
              upgradeRequestingTarget={upgradeRequestingTarget}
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

              {usingArena && rulesState ? (
                <ArenaTable
                  view={view}
                  rules={rulesState}
                  catalog={catalog}
                  room={joinedRoom}
                  seat={mySeat}
                  chat={arenaChat}
                  sound={sfxEnabled}
                  bots={botSeats}
                  onAction={sendRulesAction}
                  previewPayment={previewPayment}
                  onStandingYield={sendSetStandingYield}
                  onHold={sendSetHoldPriority}
                  onControlBot={canManageBots ? sendControlBot : undefined}
                  onDetails={setDetailsSeat}
                  onChat={() => setArenaChat(v => !v)}
                  onInvite={copyRoomLink}
                  onClassic={() => changeBoard(true)}
                  onLobby={canManageBots ? () => sendSetRulesMode(['Rules_enforced']) : undefined}
                  onLeave={() => {
                    stopNetwork();
                    clearViewer();
                    setJoinedRoom(null);
                    setConnected(false);
                  }}
                />
              ) : (() => {
                const turnEpoch = view.turn_number;
                const renderOpponent = (
                  opp: (typeof opponents)[number],
                  opts?: {
                    hideFocusButton?: boolean;
                    compactMode?: 'portrait' | 'wide';
                    switcherCount?: number;
                    switcherActiveIndex?: number;
                    switcherOpen?: boolean;
                    switcherAlert?: boolean;
                    switcherFallbackAnchors?: string;
                    onToggleSwitcher?: () => void;
                  },
                ) => (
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
                    turnEpoch={turnEpoch}
                    compactMode={opts?.compactMode}
                    switcherCount={opts?.switcherCount}
                    switcherActiveIndex={opts?.switcherActiveIndex}
                    switcherOpen={opts?.switcherOpen}
                    switcherAlert={opts?.switcherAlert}
                    switcherTargets={hiddenTargetCount}
                    switcherPinned={pinnedOpponentSeat === opp.seat}
                    onTogglePin={opts?.compactMode && opponents.length > 1 ? () => toggleOpponentPin(opp.seat) : undefined}
                    switcherFallbackAnchors={opts?.switcherFallbackAnchors}
                    onToggleSwitcher={opts?.onToggleSwitcher}
                    hideFocusButton={opts?.hideFocusButton}
                    onCommand={sendCommand}
                    canControlBot={canManageBots}
                    onControlBot={canManageBots ? sendControlBot : undefined}
                    onOpenContextMenu={handleOpenContextMenu}
                    onOpenPile={handleOpenPile}
                    onOpenPlayerDetails={setDetailsSeat}
                    onPickTargetObject={handlePickTargetObject}
                    onPickTargetPlayer={handlePickTargetPlayer}
                  />
                );

                const renderSelfBoard = (
                  compactPiles: boolean,
                  compactMode?: 'portrait' | 'wide',
                ) =>
                  selfPlayer ? (
                    <PlayerArea
                      player={selfPlayer}
                      libraryTop={libraryTop}
                      libraryPlay={libraryPlay}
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
                      turnEpoch={turnEpoch}
                      compactPiles={compactPiles}
                      compactMode={compactMode}
                      onCommand={sendCommand}
                      onOpenContextMenu={handleOpenContextMenu}
                      onOpenPile={handleOpenPile}
                      onOpenPlayerDetails={setDetailsSeat}
                      onPickTargetObject={handlePickTargetObject}
                      onPickTargetPlayer={handlePickTargetPlayer}
                    />
                  ) : null;

                const externalPlays = selfPlayer && externalPriorityChoices.length > 0 && !pendingCardChoices && (
                  <ExternalPlaysBar
                    compact={isCompact}
                    choices={externalPriorityChoices}
                    onTriggerCardChoices={triggerCardChoices}
                  />
                );

                const renderHandArc = (compactMode?: 'portrait' | 'wide') =>
                  selfPlayer ? (
                    <HandArc
                      player={selfPlayer}
                      catalog={catalog}
                      castableIds={isRulesActive ? playableCardSet : castableSet}
                      mySeat={mySeat}
                      compactMode={compactMode}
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
                  ) : null;

                const midRibbon = (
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
                );

                /* ==================== COMPACT PORTRAIT (iPhone Duo Cover / Phones) ==================== */
                if (formFactor === 'compact-portrait') {
                  const activeOppIdx = activeCarouselOpponent
                    ? Math.max(
                        0,
                        opponents.findIndex((o) => o.seat === activeCarouselOpponent.seat),
                      )
                    : 0;
                  const topStackItem = view.stack[0] ?? null;

                  return (
                    <>
                      {/* Row 1 (34px): Single-Row Compact HUD */}
                      <div className="compact-hud-bar">
                        <button
                          type="button"
                          className="compact-hud-icon-btn"
                          onClick={() => {
                            setPhasePopoverOpen(false);
                            setOppSwitcherOpen(false);
                            setStackSheetOpen(false);
                            setCompactMenuOpen(true);
                          }}
                          aria-label="Open table menu"
                          title="Table menu"
                        >
                          ☰
                        </button>

                        <div className="compact-hud-center">
                          <span className={`status-dot ${connected ? 'connected' : 'disconnected'}`} />
                          <button
                            type="button"
                            className={`compact-turn-pill ${phasePopoverOpen ? 'is-open' : ''}`}
                            onClick={() => {
                              setOppSwitcherOpen(false);
                              setStackSheetOpen(false);
                              setPhasePopoverOpen((v) => !v);
                            }}
                            title="Tap to view all turn steps"
                          >
                            <span className="compact-turn-num">T{view.turn_number}</span>
                            <span className="compact-turn-sep">·</span>
                            <span className="compact-turn-player">{activePlayerName}</span>
                            <span className="compact-turn-sep">·</span>
                            <span className="compact-turn-step">{currentStepShort}</span>
                            <span className="compact-turn-caret">▾</span>
                          </button>

                          {view.stack.length > 0 && (
                            <button
                              type="button"
                              className={`compact-stack-hud-btn ${stackSheetOpen ? 'is-open' : ''} ${
                                rulesLegalTargets && rulesLegalTargets.legalStackIds.size > 0
                                  ? 'has-legal-target'
                                  : ''
                              }`}
                              onClick={() => {
                                setPhasePopoverOpen(false);
                                setOppSwitcherOpen(false);
                                setStackSheetOpen((v) => !v);
                              }}
                              data-arrow-anchor={!stackSheetOpen ? view.stack.map((s) => `stack:${s.id}`).join(' ') : undefined}
                              title={`Open stack · ${topStackItem?.label}`}
                            >
                              STACK {view.stack.length}
                              <span className="compact-stack-preview">{topStackItem?.label}</span>
                            </button>
                          )}
                        </div>

                        <button
                          type="button"
                          className={`compact-hud-icon-btn ${ui.chatDrawerOpen ? 'active-chip' : ''}`}
                          onClick={() => tableStore.setChatDrawerOpen(!ui.chatDrawerOpen)}
                          aria-label="Toggle log and chat"
                          title="Log & Chat"
                        >
                          💬
                        </button>
                      </div>

                      {/* Rows 2–3: Opponent Header (28px) + Opponent Battlefield (1fr) */}
                      <div
                        className="compact-opp-slot"
                        onTouchStart={handleOppSwipeStart}
                        onTouchEnd={handleOppSwipeEnd}
                        onTouchCancel={() => { oppSwipeStartRef.current = null; }}
                      >
                        {activeCarouselOpponent ? (
                          renderOpponent(activeCarouselOpponent, {
                            hideFocusButton: true,
                            compactMode: 'portrait',
                            switcherCount: opponents.length,
                            switcherActiveIndex: activeOppIdx,
                            switcherOpen: oppSwitcherOpen,
                            switcherAlert: hiddenOppAlert,
                            switcherFallbackAnchors: hiddenOppFallbackAnchors,
                            onToggleSwitcher: () => {
                              setPhasePopoverOpen(false);
                              setStackSheetOpen(false);
                              setOppSwitcherOpen((v) => !v);
                            },
                          })
                        ) : (
                          <div className="compact-empty-slot">
                            {eliminatedOpponents.length ? 'All opponents eliminated' : 'Waiting for opponents…'}
                          </div>
                        )}
                      </div>

                      {/* Rows 4–5: YOUR Battlefield (1.2fr) + Single-Row Your Header (28px) */}
                      <div className="compact-self-slot">
                        {selfPlayer ? (
                          renderSelfBoard(true, 'portrait')
                        ) : (
                          <div className="compact-empty-slot">Spectating table</div>
                        )}
                      </div>

                      {/* Keep actions in the hand row, clear of the battlefield and zone chips. */}
                      <div className="compact-hand-slot">
                        {selfPlayer ? (
                          renderHandArc('portrait')
                        ) : (
                          <div className="compact-empty-hand">Spectator mode</div>
                        )}
                        {externalPlays}
                        <CompactFloatingPriority
                          view={view}
                          mySeat={mySeat}
                          rulesState={rulesState}
                          onRulesAction={sendRulesAction}
                          onSetStandingYield={sendSetStandingYield}
                          onSetHoldPriority={sendSetHoldPriority}
                          onCommand={sendCommand}
                        />
                      </div>

                      {/* Collapsible Opponent Switcher Top Sheet */}
                      {oppSwitcherOpen && opponents.length > 0 && (
                        <>
                          <div
                            className="compact-sheet-backdrop"
                            onClick={() => setOppSwitcherOpen(false)}
                          />
                          <div className="compact-opp-sheet" role="dialog" aria-label="Opponents">
                            <span className="compact-pin-hint">Pin a board to return to it each turn.</span>
                            {opponents.map((opp) => {
                              const isViewed = activeCarouselOpponent?.seat === opp.seat;
                              const isTurn = view.active_player === opp.seat;
                              const hasOppPrio = isRulesActive
                                ? rulesState?.awaiting_seat === opp.seat
                                : view.priority === opp.seat;
                              const meta = rulesPlayerMetaBySeat.get(opp.seat);
                              const bot = botBySeat.get(opp.seat);
                              const isPinned = pinnedOpponentSeat === opp.seat;
                              const oppMaxCd = opp.commander_damage.reduce(
                                (m, e) => Math.max(m, e.damage),
                                0,
                              );
                              const isLegalPlayer = Boolean(rulesLegalTargets?.legalSeats.has(opp.seat));
                              const isSelectedPlayer = rulesSelectedTarget.selectedSeat === opp.seat;
                              const targetCount = boardTargetCount(opp, rulesLegalTargets);
                              const anchorTokens = [
                                `player:${opp.seat}`,
                                ...(!isViewed ? opp.battlefield.map((o) => `obj:${o.id}`) : []),
                              ].join(' ');
                              return (
                                <div
                                  key={opp.seat}
                                  className={`compact-opp-sheet-row ${isViewed ? 'is-viewed' : ''} ${
                                    isTurn ? 'is-turn' : ''
                                  } ${isLegalPlayer ? 'is-legal-target' : ''} ${
                                    isSelectedPlayer ? 'is-selected-target' : ''
                                  }`}
                                  data-arrow-anchor={anchorTokens}
                                  onClick={() => {
                                    if (
                                      pendingPickMode === 'arrow' ||
                                      (pendingPickMode === 'rules-target' && isLegalPlayer)
                                    ) {
                                      handlePickTargetPlayer(opp.seat);
                                      setOppSwitcherOpen(false);
                                      return;
                                    }
                                    tableStore.setCarouselOpponentSeat(opp.seat);
                                    setOppSwitcherOpen(false);
                                  }}
                                >
                                  <div className="compact-opp-sheet-main">
                                    <span className="compact-opp-sheet-name">{opp.name}</span>
                                    <span className="compact-opp-sheet-badges">
                                      {isTurn && <span className="tag turn">TURN</span>}
                                      {hasOppPrio && <span className="tag prio">PRIO</span>}
                                      {bot?.status.includes('Thinking') && (
                                        <span className="tag bot-thinking">Thinking…</span>
                                      )}
                                      {isSelectedPlayer ? (
                                        <span className="carousel-target-badge is-picked">✓ TGT</span>
                                      ) : isLegalPlayer && targetCount === 1 ? (
                                        <span className="carousel-target-badge">TARGET</span>
                                      ) : targetCount > 0 ? (
                                        <span className="carousel-target-badge">{targetCount} ⌖</span>
                                      ) : null}
                                    </span>
                                  </div>
                                  <div className="compact-opp-sheet-meta">
                                    <span className="compact-opp-sheet-life">{opp.life}</span>
                                    <span>✋{opp.hand_count}</span>
                                    {meta && <span>◇{meta.open_mana_sources}</span>}
                                    <span>⚔{oppMaxCd}</span>
                                    <span>{opp.battlefield.length}p</span>
                                  </div>
                                  <div
                                    className="compact-opp-sheet-actions"
                                    onClick={(e) => e.stopPropagation()}
                                  >
                                    <button
                                      type="button"
                                      className={`compact-sheet-mini-btn ${isPinned ? 'is-pinned' : ''}`}
                                      aria-label={`${isPinned ? 'Unpin' : 'Pin'} ${opp.name}`}
                                      aria-pressed={isPinned}
                                      onClick={() => toggleOpponentPin(opp.seat)}
                                      title={
                                        isPinned
                                          ? 'Unpin (resume auto-following active turn)'
                                          : 'Pin this board for the start of each turn'
                                      }
                                    >
                                      📌
                                    </button>
                                    <button
                                      type="button"
                                      className="compact-sheet-mini-btn"
                                      onClick={() => {
                                        setOppSwitcherOpen(false);
                                        tableStore.setFocusedOpponent(opp.seat);
                                      }}
                                      title={`Inspect ${opp.name}'s full board`}
                                    >
                                      ⤢
                                    </button>
                                  </div>
                                </div>
                              );
                            })}
                          </div>
                        </>
                      )}

                      {/* Floating 12-Step Phase Popover */}
                      {phasePopoverOpen && (
                        <>
                          <div
                            className="compact-sheet-backdrop"
                            onClick={() => setPhasePopoverOpen(false)}
                          />
                          <CompactPhasePopover
                            view={view}
                            mySeat={mySeat}
                            rulesState={rulesState}
                            onSetStandingYield={sendSetStandingYield}
                            onSetHoldPriority={sendSetHoldPriority}
                            onCommand={sendCommand}
                            onClose={() => setPhasePopoverOpen(false)}
                          />
                        </>
                      )}

                      {/* Floating Stack Sheet */}
                      {stackSheetOpen && (
                        <>
                          <div
                            className="compact-sheet-backdrop"
                            onClick={() => setStackSheetOpen(false)}
                          />
                          <CompactStackSheet
                            view={view}
                            catalog={catalog}
                            mySeat={mySeat}
                            rulesState={rulesState}
                            legalTargetStackIds={rulesLegalTargets?.legalStackIds}
                            selectedTargetStackId={rulesSelectedTarget.selectedStackId}
                            onPickTargetStackItem={handlePickTargetStackItem}
                            onCommand={sendCommand}
                            onOpenStackModal={() => setShowStackModal(true)}
                            onOpenContextMenu={handleOpenContextMenu}
                            onStartArrow={handleStartArrow}
                            onClose={() => setStackSheetOpen(false)}
                          />
                        </>
                      )}
                    </>
                  );
                }

                /* ==================== COMPACT WIDE (iPhone Duo Inner Screen / Landscape Tablet) ==================== */
                if (formFactor === 'compact-wide') {
                  return (
                    <>
                      {/* Left Column (68px): Vertical Opponent Rail */}
                      <aside className="compact-left-rail">
                        <div className="compact-left-rail-top">
                          <button
                            type="button"
                            className="compact-hud-icon-btn"
                            onClick={() => setCompactMenuOpen(true)}
                            aria-label="Open table menu"
                            title="Table menu"
                          >
                            ☰
                          </button>
                          <span
                            className={`status-dot ${connected ? 'connected' : 'disconnected'}`}
                            title={connected ? 'Connected' : 'Reconnecting…'}
                          />
                        </div>

                        <div className="compact-left-rail-opps" role="tablist" aria-label="Opponents">
                          {opponents.map((opp) => {
                            const isViewed = activeCarouselOpponent?.seat === opp.seat;
                            const isTurn = view.active_player === opp.seat;
                            const hasOppPrio = isRulesActive
                              ? rulesState?.awaiting_seat === opp.seat
                              : view.priority === opp.seat;
                            const meta = rulesPlayerMetaBySeat.get(opp.seat);
                            const isPinned = pinnedOpponentSeat === opp.seat;
                            const isLegalPlayer = Boolean(rulesLegalTargets?.legalSeats.has(opp.seat));
                            const isSelectedPlayer = rulesSelectedTarget.selectedSeat === opp.seat;
                            const targetCount = boardTargetCount(opp, rulesLegalTargets);
                            const anchorTokens = [
                              `player:${opp.seat}`,
                              ...(!isViewed ? opp.battlefield.map((o) => `obj:${o.id}`) : []),
                            ].join(' ');
                            const shortName = opp.name.split(/\s+/)[0].slice(0, 8);
                            return (
                              <button
                                key={opp.seat}
                                type="button"
                                role="tab"
                                aria-selected={isViewed}
                                data-arrow-anchor={anchorTokens}
                                className={`compact-rail-opp-tile ${isViewed ? 'is-viewed' : ''} ${
                                  isTurn ? 'is-turn' : ''
                                } ${hasOppPrio ? 'has-prio' : ''} ${
                                  isLegalPlayer ? 'is-legal-target' : ''
                                } ${isSelectedPlayer ? 'is-selected-target' : ''}`}
                                onClick={() => {
                                  if (
                                    pendingPickMode === 'arrow' ||
                                    (pendingPickMode === 'rules-target' && isLegalPlayer)
                                  ) {
                                    handlePickTargetPlayer(opp.seat);
                                    return;
                                  }
                                  tableStore.setCarouselOpponentSeat(opp.seat);
                                }}
                                onDoubleClick={() => {
                                  if (pendingPickMode === 'none' && opponents.length > 1) toggleOpponentPin(opp.seat);
                                }}
                                title={`${opp.name} · ${opp.life} life${opponents.length > 1 ? ' · Double-click to pin or unpin' : ''}`}
                              >
                                <span className="compact-rail-opp-head">
                                  <span className="compact-rail-opp-name">{shortName}</span>
                                  {isPinned && <span className="compact-pin-mini">📌</span>}
                                  {hasOppPrio && <span className="compact-rail-prio-dot" />}
                                </span>
                                <span className="compact-rail-opp-life">{opp.life}</span>
                                <span className="compact-rail-opp-sub">
                                  <span>✋{opp.hand_count}</span>
                                  {meta && <span>◇{meta.open_mana_sources}</span>}
                                </span>
                                {isSelectedPlayer ? (
                                  <span className="carousel-target-badge is-picked">✓ TGT</span>
                                ) : isLegalPlayer && targetCount === 1 ? (
                                  <span className="carousel-target-badge">TARGET</span>
                                ) : targetCount > 0 ? (
                                  <span className="carousel-target-badge">{targetCount} ⌖</span>
                                ) : null}
                              </button>
                            );
                          })}
                        </div>

                        <div className="compact-left-rail-bottom">
                          <button
                            type="button"
                            className={`compact-hud-icon-btn ${ui.chatDrawerOpen ? 'active-chip' : ''}`}
                            onClick={() => tableStore.setChatDrawerOpen(!ui.chatDrawerOpen)}
                            aria-label="Toggle log and chat"
                            title="Log & Chat"
                          >
                            💬
                          </button>
                        </div>
                      </aside>

                      {/* Center Column Rows 1–2: Opponent Header (28px) + Opponent Battlefield (1fr) */}
                      <div
                        className="compact-opp-slot"
                        onTouchStart={handleOppSwipeStart}
                        onTouchEnd={handleOppSwipeEnd}
                        onTouchCancel={() => { oppSwipeStartRef.current = null; }}
                      >
                        {activeCarouselOpponent ? (
                          renderOpponent(activeCarouselOpponent, {
                            hideFocusButton: true,
                            compactMode: 'wide',
                          })
                        ) : (
                          <div className="compact-empty-slot">
                            {eliminatedOpponents.length ? 'All opponents eliminated' : 'Waiting for opponents…'}
                          </div>
                        )}
                      </div>

                      {/* Center Column Rows 3–4: YOUR Battlefield (1.15fr) + Your Header (28px) */}
                      <div className="compact-self-slot">
                        {selfPlayer ? (
                          renderSelfBoard(true, 'wide')
                        ) : (
                          <div className="compact-empty-slot">Spectating table</div>
                        )}
                      </div>

                      {/* Center Column Row 5 (74px): Hand Peek Strip */}
                      <div className="compact-hand-slot">
                        {selfPlayer ? (
                          renderHandArc('wide')
                        ) : (
                          <div className="compact-empty-hand">Spectator mode</div>
                        )}
                        {externalPlays}
                      </div>

                      {/* Right Column (128px): Vertical Turn, Phase List, Stack & Action Column */}
                      <TurnSkeletonBar
                        variant="compact-wide-rail"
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
                    </>
                  );
                }

                if (effectiveLayout === 'pod' && selfPlayer && opponents.length === 3) {
                  return (
                    <>
                      <div className="opponents-grid is-pod-top count-2">
                        {renderOpponent(opponents[0])}
                        {renderOpponent(opponents[1])}
                      </div>
                      {midRibbon}
                      <div className="self-area-wrap is-pod-bottom">
                        <div className="pod-bottom-grid">
                          <div className="self-board-slot">{renderSelfBoard(false)}</div>
                          <div className="pod-seat4-slot">{renderOpponent(opponents[2])}</div>
                        </div>
                        {externalPlays}
                        {renderHandArc()}
                      </div>
                    </>
                  );
                }

                // Default Desktop: Row (B-lite — 3 opponents across top + full-width self below)
                return (
                  <>
                    {totalOpponentSlots > 0 && (
                      <div className={`opponents-grid count-${Math.min(5, totalOpponentSlots)}`}>
                        {opponents.map((opp) => renderOpponent(opp))}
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

                    {midRibbon}

                    {selfPlayer && (
                      <div className="self-area-wrap">
                        <div className="self-board-slot">{renderSelfBoard(false)}</div>
                        {externalPlays}
                        {renderHandArc()}
                      </div>
                    )}
                  </>
                );
              })()}

              {/* Float above the turn ribbon and hand in every layout. Keep these out of
                  the board slots, which isolate their own card stacking order. */}
              {!usingArena && selfPlayer && isRulesActive && pendingCardChoices && (
                <TargetPickerOverlay
                  key={pendingCardChoices.cardId}
                  compact={isCompact}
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
              {selfPlayer && isRulesActive && rulesState &&
                (!usingArena || !rulesState.pending_prompt ||
                  rulesState.pending_prompt[0] === 'Opening_hand' ||
                  rulesState.pending_prompt[0] === 'Choose_options') &&
                (rulesState.pending_prompt || (rulesState.mulligan_status?.length ?? 0) > 0) && (
                  <RulesPromptOverlay
                    formFactor={formFactor}
                    prompt={rulesState.pending_prompt}
                    view={view}
                    viewVersion={rulesState.decision_id ?? 0}
                    mySeat={mySeat}
                    mulliganStatus={rulesState.mulligan_status}
                    catalog={catalog}
                    onRulesAction={sendRulesAction}
                  />
                )}

              {/* Phase 5 Click-to-Focus Opponent Inspection Overlay */}
              {!usingArena && focusedOpponent && (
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

        {(usingArena ? arenaChat : ui.chatDrawerOpen) && (
          <>
            {(isCompact || usingArena) && (
              <div
                className="compact-chat-backdrop"
                onClick={closeChat}
              />
            )}
            <ChatLogPanel
              mySeat={mySeat}
              onCommand={sendCommand}
              onClose={isCompact || usingArena ? closeChat : undefined}
            />
          </>
        )}
      </div>

      {/* Compact Slide-Over ☰ Menu Sheet */}
      {compactMenuOpen && isCompact && (
        <div className="compact-menu-backdrop" onClick={() => setCompactMenuOpen(false)}>
          <aside
            className="compact-menu-sheet"
            role="dialog"
            aria-label="Table menu"
            onClick={(e) => e.stopPropagation()}
          >
            <div className="compact-menu-head">
              <div className="brand-pill">
                <span className={`status-dot ${connected ? 'connected' : 'disconnected'}`} />
                <QuadrilleEmblem size={14} />
                <span>QUADRILLE</span>
              </div>
              <button
                type="button"
                className="compact-popover-close"
                onClick={() => setCompactMenuOpen(false)}
                aria-label="Close menu"
              >
                ✕
              </button>
            </div>

            <div className="compact-menu-section">
              <div className="compact-menu-row">
                <span className="room-badge">{joinedRoom}</span>
                {viewer && (
                  <span className="room-badge">
                    {viewer[0] === 'Spectator' ? 'Spectator' : `Seat ${viewer[1] + 1}`}
                  </span>
                )}
                {!ui.stressMode && isRulesEnforced && (
                  <span className="mode-pill-badge cr">CR RULES</span>
                )}
              </div>
              {!ui.stressMode && (
                <button
                  type="button"
                  onClick={() => {
                    void copyRoomLink();
                    setCompactMenuOpen(false);
                  }}
                >
                  Copy Room Link
                </button>
              )}
            </div>

            {isRulesLocked && (selfPlayer || activeCarouselOpponent) && (
              <div className="compact-menu-section compact-inspect">
                <div className="compact-menu-label">Inspect cards</div>
                {[selfPlayer, activeCarouselOpponent].map((player) => player && (
                  <button
                    key={player.seat}
                    type="button"
                    onClick={() => {
                      setCompactMenuOpen(false);
                      handleOpenPile(player.seat, 'battlefield');
                    }}
                  >
                    {player === selfPlayer ? 'My battlefield' : `${player.name}'s battlefield`} ({player.battlefield.length})
                  </button>
                ))}
              </div>
            )}

            {eliminatedOpponents.length > 0 && (
              <div className="compact-menu-section compact-inspect">
                <div className="compact-menu-label">Eliminated opponents</div>
                {eliminatedOpponents.map((o) => (
                  <button
                    type="button"
                    key={o.seat}
                    onClick={() => {
                      setCompactMenuOpen(false);
                      tableStore.setFocusedOpponent(o.seat);
                    }}
                  >
                    Inspect {o.name} · Out
                  </button>
                ))}
              </div>
            )}

            <div className="compact-menu-section">
              <div className="compact-menu-label">Layout</div>
              <div className="layout-mode-pills compact-menu-pills" role="group" aria-label="Table layout mode">
                {(['auto', 'pod', 'row', 'carousel'] as TableLayoutMode[]).map((mode) => (
                  <button
                    key={mode}
                    type="button"
                    className={ui.layoutMode === mode ? 'active' : ''}
                    onClick={() => {
                      tableStore.setLayoutMode(mode);
                      setCompactMenuOpen(false);
                    }}
                  >
                    {mode === 'auto'
                      ? 'Auto'
                      : mode === 'pod'
                        ? 'Pod'
                        : mode === 'row'
                          ? 'Row'
                          : '1v1'}
                  </button>
                ))}
              </div>
            </div>

            <div className="compact-menu-section">
              <div className="compact-menu-label">Preferences</div>
              <div className="compact-menu-row">
                <ThemeToggle theme={ui.theme} />
                <button
                  type="button"
                  className={sfxEnabled ? 'active-chip' : ''}
                  onClick={() => sfx.toggle()}
                >
                  {sfxEnabled ? '🔊 SFX' : '🔇 Muted'}
                </button>
              </div>
              {mySeat !== null && isRulesActive && rulesState && (
                <button
                  type="button"
                  className={`rules-hold-toggle ${
                    rulesState.my_hold_priority ? 'is-full-control' : 'is-smart'
                  }`}
                  onClick={() => sendSetHoldPriority(!rulesState.my_hold_priority)}
                >
                  {rulesState.my_hold_priority ? 'Full Control: ON' : 'Auto-Pass: Smart'}
                </button>
              )}
            </div>

            {mySeat !== null && !isRulesLocked && (
              <div className="compact-menu-section">
                <div className="compact-menu-label">Table Actions</div>
                <div className="compact-menu-grid">
                  {!ui.stressMode && (
                    <>
                      <button
                        type="button"
                        className="primary"
                        onClick={() => {
                          setCompactMenuOpen(false);
                          setShowDeckImport(true);
                        }}
                      >
                        Import Deck
                      </button>
                      <button
                        type="button"
                        onClick={() => {
                          setCompactMenuOpen(false);
                          setShowRefineWorkbench(true);
                        }}
                      >
                        Refine Deck
                      </button>
                    </>
                  )}
                  <button
                    type="button"
                    onClick={() => {
                      setCompactMenuOpen(false);
                      setShowTokenCreator(true);
                    }}
                  >
                    + Token
                  </button>
                  <button
                    type="button"
                    onClick={() => {
                      sfx.tap(false);
                      sendCommand(cmd.untapAll(mySeat));
                      setCompactMenuOpen(false);
                    }}
                  >
                    Untap All
                  </button>
                  <button
                    type="button"
                    onClick={() => {
                      sfx.draw();
                      sendCommand(cmd.draw(mySeat, 1));
                    }}
                  >
                    Draw 1
                  </button>
                  <button
                    type="button"
                    onClick={() => {
                      sendCommand(cmd.rollDie(20));
                      setCompactMenuOpen(false);
                    }}
                  >
                    d20
                  </button>
                  <button
                    type="button"
                    onClick={() => {
                      sendCommand(cmd.flipCoin());
                      setCompactMenuOpen(false);
                    }}
                  >
                    Coin
                  </button>
                  <button
                    type="button"
                    disabled={!canUndo}
                    onClick={() => {
                      sfx.undo();
                      sendCommand(cmd.undo());
                    }}
                  >
                    Undo
                  </button>
                  {view && view.arrows.length > 0 && (
                    <button
                      type="button"
                      onClick={() => {
                        sendCommand(cmd.clearArrows());
                        setCompactMenuOpen(false);
                      }}
                    >
                      Clear Arrows
                    </button>
                  )}
                </div>
              </div>
            )}

            <div className="compact-menu-section compact-menu-footer">
              {view && canManageBots && !isRulesEnforced && emptySeatCount > 0 && (
                <button
                  type="button"
                  className="bot-add-topbar"
                  disabled={addingBot}
                  onClick={() => {
                    setCompactMenuOpen(false);
                    setAddBotModalTarget({ mode: 'table', seatNumber: view.players.length + 1 });
                  }}
                >
                  + Add Bot ({emptySeatCount} open)
                </button>
              )}
              {canSwitchToRulesEnforced && (
                <button
                  type="button"
                  className="mode-switch-btn"
                  onClick={() => {
                    sendSetRulesMode(['Rules_enforced']);
                    setCompactMenuOpen(false);
                  }}
                >
                  Switch to CR Rules
                </button>
              )}
              {isRulesLocked && !usingArena && <button onClick={() => changeBoard(false)}>Observatory</button>}
              {isRulesLocked && canManageBots && (
                <button
                  type="button"
                  className="warn"
                  onClick={() => {
                    sendSetRulesMode(['Rules_enforced']);
                    setCompactMenuOpen(false);
                  }}
                >
                  Return to Lobby
                </button>
              )}
              {!ui.stressMode && (
                <button
                  type="button"
                  onClick={() => {
                    stopNetwork();
                    tableStore.resetSession();
                    setJoinedRoom(null);
                    setConnected(false);
                    setCompactMenuOpen(false);
                  }}
                >
                  Leave Room
                </button>
              )}
            </div>
          </aside>
        </div>
      )}

      {/* Single lightweight <canvas> VFX overlay (luminous targeting beams + particles, sleeps at idle) */}
      {view && !usingArena && (
        <VfxCanvas
          arrows={view.arrows}
          version={version}
          focusKey={`${ui.focusedOpponentSeat ?? ''}:${formFactor}:${effectiveLayout}:${activeCarouselOpponent?.seat ?? ''}:${oppSwitcherOpen ? 1 : 0}:${stackSheetOpen ? 1 : 0}`}
        />
      )}

      {/* Isolated 2.5D velocity-tilted drag ghost & hover zoom */}
      <DragGhost />
      <CardZoom formFactor={formFactor} />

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
          onRequestEngineUpgrade={handleRequestEngineUpgrade}
          upgradeRequesting={upgradeRequestingTarget !== null}
          compileDisabledReason={isRulesLocked ? 'Unavailable while a CR game is in progress' : null}
        />
      )}

      {showRefineWorkbench && (
        <React.Suspense fallback={null}>
          <RefineWorkbenchModal
            onClose={() => setShowRefineWorkbench(false)}
            presets={botPresets}
            onLoadDeckIntoSeat={
              mySeat !== null && !isRulesLocked
                ? (deckText) => handleImportDeck(deckText, true)
                : undefined
            }
          />
        </React.Suspense>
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
          title={`${openPilePlayer.name}'s ${PILE_NAMES[openPile.pile]}`}
          objects={openPilePlayer[openPile.pile]}
          catalog={catalog}
          mySeat={mySeat}
          isRulesActive={isRulesLocked}
          playableCardIds={isRulesActive && !pendingCardChoices ? playableCardSet : undefined}
          onRulesCardClick={handleRulesCardClick}
          legalTargetObjectIds={rulesLegalTargets?.legalObjectIds}
          onPickTargetObject={handlePickTargetObject}
          onClose={() => setOpenPile(null)}
          onCommand={sendCommand}
        />
      )}

      {/* The initial View can arrive before Rules_state. Wait for an explicit
          manual room before offering shuffle, reorder and draw commands. */}
      {rulesState?.mode[0] === 'Manual' && view?.library_view && showLibraryModal && (
        <LibraryViewerModal
          libraryView={view.library_view}
          onClose={() => setShowLibraryModal(false)}
          onCommand={sendCommand}
        />
      )}

      {detailsPlayer && view && (
        <PlayerDetailsModal
          player={detailsPlayer}
          wishboard={rulesPlayerMetaBySeat.get(detailsPlayer.seat)?.wishboard}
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

      {toast && <div className="toast-bar" role="status">{toast}</div>}
    </div>
  );
};
