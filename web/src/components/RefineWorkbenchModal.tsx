import React, { useCallback, useEffect, useRef, useState, useSyncExternalStore } from 'react';
import { BotPresetDeck } from '../protocol';

type BracketTierTag =
  | ['Bracket_1']
  | ['Bracket_2']
  | ['Bracket_3']
  | ['Bracket_4']
  | ['Bracket_5'];

type StageStatusTag =
  | ['Not_run']
  | ['Passed']
  | ['Needs_refinement']
  | ['Warning'];

type EngineKindTag = ['Cr_engine'];

interface DslCoverage {
  total_cards: number;
  unique_cards: number;
  full_cards: number;
  partial_cards: number;
  fallback_cards: number;
  unique_full: number;
  unique_partial: number;
  unique_fallback: number;
  coverage_ratio: number;
  fallback_names: string[];
}

interface BracketMetrics {
  total_cards: number;
  lands: number;
  tapped_lands: number;
  tapped_land_ratio: number;
  avg_nonland_cmc: number;
  ramp_count: number;
  fast_mana_count: number;
  card_draw_count: number;
  tutor_count: number;
  interaction_count: number;
}

interface BracketReport {
  deck_name: string;
  commanders: string[];
  minimum_bracket: BracketTierTag;
  estimated_bracket: BracketTierTag;
  power_score: number;
  game_changers: string[];
  mass_land_denial: string[];
  extra_turn_chaining: boolean;
  metrics: BracketMetrics;
  downgrade_suggestions: string[];
}

interface CatalogAuditReport {
  coverage_rate: number;
  missing_cards: string[];
}

interface Stage0Report {
  target_bracket: BracketTierTag;
  bracket: BracketReport;
  catalog_audit: CatalogAuditReport;
  dsl_coverage: DslCoverage;
  legality_issues: string[];
  status: StageStatusTag;
  diagnostics: string[];
}

interface Stage1Report {
  num_games: number;
  turn_limit: number;
  strategy: string;
  bracket_with_velocity: BracketReport;
  keep_opening_seven_rate: number;
  avg_mulligans: number;
  turn_3_lands_mean: number | null;
  turn_5_lands_mean: number | null;
  turn_3_mana_mean: number | null;
  turn_5_mana_mean: number | null;
  turn_5_hand_size_mean: number | null;
  commander_cast_rate: number;
  commander_cast_turn_mean: number | null;
  fastest_combo_turn_median: number | null;
  status: StageStatusTag;
  diagnostics: string[];
}

interface Stage2Report {
  engine: EngineKindTag;
  benchmark_pod_label: string;
  games_played: number;
  decisive_games: number;
  failed_games: number;
  draws: number;
  candidate_wins: number;
  candidate_win_rate: number;
  decisive_win_rate: number;
  ci95_low: number;
  ci95_high: number;
  avg_turns: number;
  wins_by_deck: [string, number][];
  dsl_coverage: DslCoverage;
  status: StageStatusTag;
  diagnostics: string[];
}

interface CardPlayTelemetry {
  card_name: string;
  times_drawn: number;
  times_cast: number;
  times_stranded: number;
}

interface Stage3Report {
  engine: EngineKindTag;
  model: string;
  pilot_mode: string;
  benchmark_pod_label: string;
  games_played: number;
  failed_games: number;
  draws: number;
  candidate_wins: number;
  candidate_win_rate: number;
  avg_turns: number;
  avg_utterances_per_game: number;
  deals_agreed: number;
  deals_honored: number;
  deals_broken: number;
  wins_by_deck: [string, number][];
  dead_cards: CardPlayTelemetry[];
  key_cards: CardPlayTelemetry[];
  llm_critique: string | null;
  sample_transcript_lines: string[];
  status: StageStatusTag;
  diagnostics: string[];
}

interface SwapDelta {
  bracket_before: BracketTierTag;
  bracket_after: BracketTierTag;
  minimum_bracket_before: BracketTierTag;
  minimum_bracket_after: BracketTierTag;
  power_score_before: number;
  power_score_after: number;
  keep_rate_delta: number;
  turn_3_mana_delta: number;
  turn_5_mana_delta: number;
  commander_turn_delta: number | null;
  avg_cmc_delta: number;
}

interface SwapProposal {
  id: string;
  cut: string;
  add: string;
  category: string;
  reason: string;
  source: string;
  delta: SwapDelta | null;
  approved: boolean;
}

interface Revision {
  version: number;
  created_at_iso: string;
  deck_name: string;
  deck_text: string;
  applied_swaps: SwapProposal[];
  note: string;
  stage_0: Stage0Report | null;
  stage_1: Stage1Report | null;
  stage_2: Stage2Report | null;
  stage_3: Stage3Report | null;
  llm_critique: string | null;
  proposals: SwapProposal[];
}

interface SessionSummary {
  id: string;
  deck_name: string;
  target_bracket: BracketTierTag;
  current_version: number;
}

interface RefineSession extends SessionSummary {
  locked_cards: string[];
  benchmark_pod_path: string | null;
  engine: EngineKindTag;
  revisions: Revision[];
}

interface RefineWorkbenchModalProps {
  onClose: () => void;
  presets: BotPresetDeck[];
  onLoadDeckIntoSeat?: (deckText: string) => void;
}

function tierToInt(tag: BracketTierTag): number {
  switch (tag[0]) {
    case 'Bracket_1':
      return 1;
    case 'Bracket_2':
      return 2;
    case 'Bracket_3':
      return 3;
    case 'Bracket_4':
      return 4;
    case 'Bracket_5':
      return 5;
  }
}

function tierName(tag: BracketTierTag): string {
  switch (tag[0]) {
    case 'Bracket_1':
      return 'Exhibition';
    case 'Bracket_2':
      return 'Battlecruiser';
    case 'Bracket_3':
      return 'Clash';
    case 'Bracket_4':
      return 'High-Power';
    case 'Bracket_5':
      return 'Unlimited';
  }
}

function tierLabel(tag: BracketTierTag): string {
  return `B${tierToInt(tag)}`;
}

function formatBracketLabel(tag: BracketTierTag): string {
  return `${tierLabel(tag)} ${tierName(tag)}`;
}

function statusLabel(tag: StageStatusTag): string {
  switch (tag[0]) {
    case 'Passed':
      return 'Passed';
    case 'Needs_refinement':
      return 'Needs Tuning';
    case 'Warning':
      return 'Warning';
    case 'Not_run':
      return 'Not Run';
  }
}

function statusClass(tag: StageStatusTag): string {
  switch (tag[0]) {
    case 'Passed':
      return 'is-passed';
    case 'Needs_refinement':
      return 'is-needs';
    case 'Warning':
      return 'is-warn';
    default:
      return '';
  }
}

function pct(x: number): string {
  return `${(x * 100).toFixed(1)}%`;
}

function signedPct(x: number): string {
  const v = x * 100;
  return `${v >= 0 ? '+' : ''}${v.toFixed(1)}%`;
}

function signedNum(x: number): string {
  return `${x >= 0 ? '+' : ''}${x.toFixed(2)}`;
}

interface SessionIndex {
  sessions: (SessionSummary | RefineSession)[];
  active_session?: RefineSession | null;
  sparky_default_model?: string;
}

type Selection =
  | { state: 'loading'; id: string }
  | { state: 'failed'; id: string; message: string }
  | { state: 'ready'; session: RefineSession };

interface SessionList {
  sessions: SessionSummary[];
  selected: Selection | null;
}

type EditList = (list: SessionList) => SessionList;
type ChangeList = (edit: EditList) => void;

function selectedId(selected: Selection | null) {
  return selected?.state === 'ready' ? selected.session.id : selected?.id;
}

function validSummary(row: SessionSummary) {
  return typeof row?.id === 'string' && /^[A-Za-z0-9_-]{1,80}$/.test(row.id) &&
    typeof row.deck_name === 'string' && Number.isInteger(row.current_version) &&
    Array.isArray(row.target_bracket) && row.target_bracket.length === 1 && !!tierToInt(row.target_bracket);
}

function summary({ id, deck_name, target_bracket, current_version }: SessionSummary): SessionSummary {
  return { id, deck_name, target_bracket, current_version };
}

function validDetail(session: RefineSession) {
  return validSummary(session) && Array.isArray(session.locked_cards) &&
    session.locked_cards.every(card => typeof card === 'string') &&
    Array.isArray(session.revisions) && session.revisions.length > 0 &&
    session.revisions.every(r => Number.isInteger(r?.version) && typeof r.deck_text === 'string' &&
      Array.isArray(r.proposals) && r.proposals.every(p => typeof p?.id === 'string'));
}

function checkDetail(session: RefineSession, expectedId?: string) {
  if (!validDetail(session) || (expectedId !== undefined && session.id !== expectedId)) {
    throw new Error('Invalid session detail from the refinement server.');
  }
}

function initialList(index: SessionIndex): SessionList {
  if (!Array.isArray(index.sessions)) throw new Error('Invalid session list.');
  // An older server can list backups with the same embedded ID. Without
  // filenames there is no way to tell which of those rows is addressable.
  const unique = new Map<string, SessionSummary | RefineSession | null>();
  let hasInlineDetails = false;
  for (const row of index.sessions) {
    if (typeof row?.id !== 'string') continue;
    if ('revisions' in row) hasInlineDetails = true;
    unique.set(row.id, unique.has(row.id) ? null : row);
  }
  const fullList = hasInlineDetails && !('active_session' in index);
  const sessions: SessionSummary[] = [];
  for (const row of unique.values()) {
    if (!row) continue;
    if ('revisions' in row) {
      if (!validDetail(row)) continue;
    } else if (fullList || !validSummary(row)) continue;
    sessions.push(summary(row));
  }
  const first = sessions[0];
  if (!first) return { sessions, selected: null };
  const inline = unique.get(first.id);
  const detail = index.active_session ?? (inline && 'revisions' in inline ? inline : null);
  if (detail?.id !== first.id || !validDetail(detail)) {
    return { sessions, selected: { state: 'loading', id: first.id } };
  }
  sessions[0] = summary(detail);
  return { sessions, selected: { state: 'ready', session: detail } };
}

// React can keep the previous render's state after a same-version edit. Keep
// one list per owner and subscribe to its generation, never the history itself.
function sessionStore(index: SessionIndex, owner: AbortSignal) {
  let list = initialList(index);
  let generation = 0;
  const listeners = new Set<() => void>();
  // A superseded fetch can still hold its completion callback after unmount.
  // Drop the private data even if that request never settles.
  owner.addEventListener('abort', () => {
    list = { sessions: [], selected: null };
    listeners.clear();
  }, { once: true });
  function subscribe(listener: () => void) {
    listeners.add(listener);
    return () => { listeners.delete(listener); };
  }
  function changeList(edit: EditList) {
    if (owner.aborted) return;
    const next = edit(list);
    if (next === list) return;
    list = next;
    generation++;
    for (const listener of listeners) listener();
  }
  function revision() {
    if (list.selected?.state !== 'ready') return null;
    const { revisions, current_version } = list.selected.session;
    return revisions.find(r => r.version === current_version) ?? revisions[revisions.length - 1];
  }
  return { subscribe, changeList, revision, snapshot: () => generation, read: () => list };
}

// Scope the bearer to this modal and these same-origin API requests. Keep the
// Access cookie for the tunnel, but never follow a redirect with the bearer.
function ownerClient(token: string, owner: AbortSignal, lock: (reason: string) => void) {
  return async function apiJson<T>(
    url: `/api/refine/${string}`,
    init?: Pick<RequestInit, 'method' | 'body' | 'signal'>,
  ): Promise<T> {
    // Detail reads have a shorter lifetime. Their effect aborts the request
    // on selection change or unmount. Check both lifetimes before committing.
    const signal = init?.signal ?? owner;
    const checkActive = () => {
      if (owner.aborted || signal.aborted) throw new DOMException('Request cancelled', 'AbortError');
    };
    checkActive();
    const resp = await fetch(url, {
      ...init,
      signal,
      mode: 'same-origin',
      credentials: 'same-origin',
      cache: 'no-store',
      redirect: 'error',
      // With no-referrer, WebKit can send a null Origin on same-origin writes.
      // Allow only the origin, never the room URL, for those requests.
      referrerPolicy: init?.method === 'POST' || init?.method === 'DELETE' ? 'origin' : 'no-referrer',
      headers: {
        'Content-Type': 'application/json',
        Authorization: `Bearer ${token}`,
      },
    });
    // A superseded request must not lock a newer selection or owner.
    checkActive();
    if (resp.status === 401 || resp.status === 403) {
      const reason = resp.status === 401
        ? 'The server rejected the owner token. Try again.'
        : 'Refinement is disabled or this browser origin is not allowed.';
      lock(reason);
      throw new Error(reason);
    }
    const data = await resp.json().catch(() => null);
    checkActive();
    if (!resp.ok) {
      throw new Error(typeof data?.error === 'string' ? data.error : `Request failed (${resp.status})`);
    }
    if (!data) throw new Error('Invalid response from the refinement server.');
    return data as T;
  };
}

type SessionAction = 'config' | 'run' | 'propose' | 'proposals' | 'apply' | 'delete';

function sessionWriter(apiJson: ReturnType<typeof ownerClient>, legacy: boolean) {
  return async function writeSession<T>(id: string, action: SessionAction, body?: unknown) {
    const path = `/api/refine/sessions/${encodeURIComponent(id)}` as const;
    // Legacy listings give no guarantee that <id>.json belongs to this ID.
    // Check the target before a write, including deletion of an inactive row.
    if (legacy) checkDetail(await apiJson<RefineSession>(path), id);
    return action === 'delete'
      ? apiJson<T>(path, { method: 'DELETE' })
      : apiJson<T>(`${path}/${action}`, { method: 'POST', body: JSON.stringify(body) });
  };
}

interface OwnerAccess {
  store: ReturnType<typeof sessionStore>;
  model?: string;
  apiJson: ReturnType<typeof ownerClient>;
  writeSession: ReturnType<typeof sessionWriter>;
}

export const RefineWorkbenchModal: React.FC<RefineWorkbenchModalProps> = (props) => {
  // A denial unmounts the entire owner, including its client and session store.
  const [gate, setGate] = useState({ attempt: 0, reason: null as string | null });
  const lock = useCallback((reason: string) => {
    setGate(previous => ({ attempt: previous.attempt + 1, reason }));
  }, []);
  return <WorkbenchOwner key={gate.attempt} {...props} reason={gate.reason} lock={lock} />;
};

const WorkbenchOwner: React.FC<RefineWorkbenchModalProps & {
  reason: string | null;
  lock: (reason: string) => void;
}> = ({ reason, lock, ...props }) => {
  const [access, setAccess] = useState<OwnerAccess | null>(null);
  const [checking, setChecking] = useState(false);
  const [error, setError] = useState(reason);
  const input = useRef<HTMLInputElement>(null);
  const pending = useRef<AbortController | null>(null);
  useEffect(() => () => {
    pending.current?.abort();
    pending.current = null;
  }, []);

  const { protocol, hostname } = window.location;
  const secure = protocol === 'https:' ||
    (protocol === 'http:' && ['localhost', '127.0.0.1', '[::1]'].includes(hostname));

  async function unlock(event: React.FormEvent) {
    event.preventDefault();
    if (!secure || checking || !input.current) return;
    const token = input.current.value.trim();
    input.current.value = '';
    if (!/^[0-9a-f]{64}$/i.test(token)) {
      setError('Enter the 64 hexadecimal characters from the owner token file.');
      return;
    }
    setError(null);
    setChecking(true);
    pending.current?.abort();
    const controller = new AbortController();
    pending.current = controller;
    const apiJson = ownerClient(token, controller.signal, (reason) => {
      controller.abort();
      lock(reason);
    });
    try {
      const index = await apiJson<SessionIndex>('/api/refine/sessions?summary=1');
      if (!controller.signal.aborted) {
        const writeSession = sessionWriter(apiJson, !('active_session' in index));
        const store = sessionStore(index, controller.signal);
        setAccess({ store, model: index.sparky_default_model, apiJson, writeSession });
      }
    } catch (err) {
      if (!controller.signal.aborted) setError(err instanceof Error ? err.message : 'Unable to unlock.');
    } finally {
      if (pending.current === controller) setChecking(false);
    }
  }

  if (access) return <Workbench {...props} {...access} />;
  return (
    <div className="modal-backdrop" onClick={props.onClose}>
      <form
        className="modal-box"
        role="dialog"
        aria-modal="true"
        aria-labelledby="refine-title"
        autoComplete="off"
        onSubmit={unlock}
        onClick={(event) => event.stopPropagation()}
      >
        <div className="modal-header">
          <h2 id="refine-title">Deck Refinement Workbench</h2>
          <button type="button" aria-label="Close" onClick={props.onClose}>✕</button>
        </div>
        <div className="modal-body">
          {secure ? (
            <>
              <div className="form-field">
                <label htmlFor="refine-token">Owner token</label>
                <input ref={input} id="refine-token" type="password" autoComplete="off"
                  autoFocus required spellCheck={false} disabled={checking} />
              </div>
              <p className="modal-muted-note">
                Use the private token configured with <code>-refine-token-file</code>.
                Closing the workbench locks it again.
              </p>
              {error && <div role="alert" className="refine-banner is-error">{error}</div>}
            </>
          ) : (
            <div role="alert" className="refine-banner is-error">
              Open the table over HTTPS or on localhost to enter an owner token.
            </div>
          )}
        </div>
        <div className="modal-footer">
          <button type="button" onClick={props.onClose}>Cancel</button>
          {secure && <button type="submit" className="primary" disabled={checking}>
            {checking ? 'Checking…' : 'Unlock workbench'}
          </button>}
        </div>
      </form>
    </div>
  );
};

// Loading and then displaying a detail should only redraw the affected rows.
const SessionItem = React.memo(function SessionItem({ session, active, busy, onSelect, onDelete }: {
  session: SessionSummary;
  active: boolean;
  busy: boolean;
  onSelect: (id: string) => void;
  onDelete: (id: string) => void;
}) {
  return (
    <div
      className={`refine-session-item ${active ? 'is-active' : ''}`}
      onClick={() => onSelect(session.id)}
    >
      <button type="button" className="refine-session-title" aria-current={active} disabled={busy}>
        <span>{session.deck_name}</span>
        <span
          className={`bracket-badge b${tierToInt(session.target_bracket)}`}
          title={formatBracketLabel(session.target_bracket)}
        >
          {tierLabel(session.target_bracket)}
        </span>
      </button>
      <div className="refine-session-meta">
        <span>v{session.current_version} · CR</span>
        <button
          type="button"
          className="refine-del-btn"
          title="Delete session"
          disabled={busy}
          onClick={(e) => {
            e.stopPropagation();
            onDelete(session.id);
          }}
        >
          ✕
        </button>
      </div>
    </div>
  );
});

// Keep memoized row handlers in a scope that never captures a full history.
// Rows live across selections and would otherwise keep old revisions alive.
function useSessionActions(
  apiJson: OwnerAccess['apiJson'],
  writeSession: OwnerAccess['writeSession'],
  changeList: ChangeList,
  pendingId: string | null,
) {
  const [showNewForm, setShowNewForm] = useState(false);
  const [busyLabel, setBusyLabel] = useState<string | null>(null);
  const [errorMsg, setErrorMsg] = useState<string | null>(null);
  const [infoMsg, setInfoMsg] = useState<string | null>(null);
  const copyRequest = useRef(0);

  const upsertSession = useCallback((session: RefineSession, expectedId?: string) => {
    checkDetail(session, expectedId);
    const entry = summary(session);
    changeList(current => {
      if (expectedId !== undefined && selectedId(current.selected) !== expectedId) return current;
      const sessions = [...current.sessions];
      const idx = sessions.findIndex(s => s.id === entry.id);
      if (idx === -1) sessions.unshift(entry);
      else sessions[idx] = entry;
      return { sessions, selected: { state: 'ready', session } };
    });
  }, [changeList]);

  // Reads can be superseded by another selection. Pause them during writes so
  // a late read cannot restore a deleted session or overwrite a new one.
  const loadingId = !showNewForm && !busyLabel ? pendingId : null;
  useEffect(() => {
    if (loadingId === null) return;
    const controller = new AbortController();
    const { signal } = controller;
    void apiJson<RefineSession>(`/api/refine/sessions/${encodeURIComponent(loadingId)}`, { signal })
      .then(session => {
        if (!signal.aborted) upsertSession(session, loadingId);
      })
      .catch(err => {
        if (signal.aborted) return;
        const message = err instanceof Error ? err.message : String(err);
        changeList(current => selectedId(current.selected) === loadingId
          ? { sessions: current.sessions, selected: { state: 'failed', id: loadingId, message } }
          : current);
      });
    return () => controller.abort();
  }, [loadingId, apiJson, upsertSession, changeList]);

  const selectSession = useCallback((id: string) => {
    if (busyLabel !== null) return;
    setShowNewForm(false);
    setErrorMsg(null);
    setInfoMsg(null);
    changeList(current => {
      if (id === selectedId(current.selected) && current.selected?.state !== 'failed') return current;
      return { sessions: current.sessions, selected: { state: 'loading', id } };
    });
  }, [busyLabel, changeList]);

  const handleDeleteSession = useCallback(async (id: string) => {
    if (busyLabel !== null) return;
    copyRequest.current++;
    setErrorMsg(null);
    setInfoMsg(null);
    setBusyLabel(`Deleting session ${id}…`);
    try {
      const result = await writeSession<{ deleted: string }>(id, 'delete');
      if (result.deleted !== id) throw new Error('Invalid deletion response from the refinement server.');
      changeList(current => {
        const sessions = current.sessions.filter(s => s.id !== id);
        let selected = current.selected;
        if (selectedId(selected) === id) {
          selected = sessions.length ? { state: 'loading', id: sessions[0].id } : null;
        }
        return { sessions, selected };
      });
    } catch (err) {
      setErrorMsg(err instanceof Error ? err.message : String(err));
    } finally {
      setBusyLabel(null);
    }
  }, [writeSession, busyLabel, changeList]);

  return {
    showNewForm, setShowNewForm, busyLabel, setBusyLabel, errorMsg, setErrorMsg, infoMsg, setInfoMsg,
    upsertSession, selectSession, handleDeleteSession, copyRequest,
  };
}

// Keep a pending clipboard operation independent of the owner and the rendered session.
async function copyDecklist(
  text: string,
  version: number,
  copyRequest: React.RefObject<number>,
  setInfoMsg: (message: string) => void,
  setErrorMsg: (message: string) => void,
) {
  if (!navigator.clipboard?.writeText) {
    setErrorMsg('Clipboard API unavailable in this browser context.');
    return;
  }
  const request = ++copyRequest.current;
  try {
    await navigator.clipboard.writeText(text);
    if (copyRequest.current === request) setInfoMsg(`Copied v${version} decklist to clipboard.`);
  } catch {
    if (copyRequest.current === request) setErrorMsg('Failed to copy decklist to clipboard.');
  }
}

const Workbench: React.FC<RefineWorkbenchModalProps & OwnerAccess> = ({
  onClose,
  presets,
  onLoadDeckIntoSeat,
  store,
  model = 'NemoChonk-Nano-95B-A7B-Preview',
  apiJson,
  writeSession,
}) => {
  const generation = useSyncExternalStore(store.subscribe, store.snapshot);
  const { sessions, selected } = store.read();
  const {
    showNewForm, setShowNewForm, busyLabel, setBusyLabel, errorMsg, setErrorMsg, infoMsg, setInfoMsg,
    upsertSession, selectSession, handleDeleteSession, copyRequest,
  } = useSessionActions(apiJson, writeSession, store.changeList, selected?.state === 'loading' ? selected.id : null);

  // New session form
  const [newSource, setNewSource] = useState<'preset' | 'paste'>(presets.length > 0 ? 'preset' : 'paste');
  const [newPresetId, setNewPresetId] = useState(presets[0]?.id ?? '');
  const [newDeckName, setNewDeckName] = useState('');
  const [newDeckText, setNewDeckText] = useState('');
  const [newTargetBracket, setNewTargetBracket] = useState<number>(3);
  const [newEngine, setNewEngine] = useState<'cr'>('cr');
  const [newLockedText, setNewLockedText] = useState('');

  // Stage run controls
  const [stage1Games, setStage1Games] = useState(1000);
  const [stage2Games, setStage2Games] = useState(24);
  const [stage3Games, setStage3Games] = useState(2);
  const [stage3UseSparky, setStage3UseSparky] = useState(true);

  // Proposal selection + custom swap + lock input
  const [selectedIds, setSelectedIds] = useState<Record<string, boolean>>({});
  const [customCut, setCustomCut] = useState('');
  const [customAdd, setCustomAdd] = useState('');
  const [customReason, setCustomReason] = useState('');
  const [lockInput, setLockInput] = useState('');
  const [showTranscript, setShowTranscript] = useState(false);
  const [showHistory, setShowHistory] = useState(false);

  // Earlier render callbacks can survive a write. Capture only the IDs and
  // control values they need, and read the current deck at click time.
  const activeId = selectedId(selected);
  const failed = selected?.state === 'failed' ? selected : null;
  const activeSession = selected?.state === 'ready' ? selected.session : null;
  const readyId = activeSession?.id;
  const activeRev = store.revision();

  useEffect(() => () => { copyRequest.current++; }, [generation, showNewForm, copyRequest]);

  useEffect(() => {
    setCustomCut('');
    setCustomAdd('');
    setCustomReason('');
    setLockInput('');
    setShowTranscript(false);
    setShowHistory(false);
  }, [activeId]);

  // Sync preset selection when presets arrive asynchronously from /api/bot-presets
  useEffect(() => {
    if (presets.length === 0) {
      setNewSource('paste');
      return;
    }
    setNewPresetId((prev) =>
      prev && presets.some((p) => p.id === prev) ? prev : presets[0].id,
    );
  }, [presets]);

  const proposalIds = activeRev?.proposals.map(p => p.id) ?? [];
  const proposalIdsKey = proposalIds.join('\0');

  // Reset selected proposal checkboxes when revision or proposal IDs change.
  useEffect(() => {
    const next: Record<string, boolean> = {};
    for (const id of proposalIds) next[id] = true;
    setSelectedIds(next);
  }, [readyId, activeRev?.version, proposalIdsKey]);

  function updateLocks(change: (cards: string[]) => string[]) {
    const { selected } = store.read();
    if (selected?.state !== 'ready' || selected.session.id !== readyId) return;
    void handleUpdateConfig({ locked_cards: change(selected.session.locked_cards) });
  }

  async function handleCreateSession() {
    if (busyLabel !== null) return;
    setErrorMsg(null);
    setInfoMsg(null);
    setBusyLabel('Creating session & running Stage 0 audit…');
    try {
      const locked_cards = newLockedText
        .split(/[\n,]/)
        .map((s) => s.trim())
        .filter(Boolean);
      const body: Record<string, unknown> = {
        target_bracket: newTargetBracket,
        engine: newEngine,
        locked_cards,
      };
      if (newSource === 'preset') {
        body.preset_id = newPresetId;
      } else {
        body.deck_text = newDeckText;
        if (newDeckName.trim()) body.deck_name = newDeckName.trim();
      }
      const sess = await apiJson<RefineSession>('/api/refine/sessions', {
        method: 'POST',
        body: JSON.stringify(body),
      });
      upsertSession(sess);
      setShowNewForm(false);
      setInfoMsg(`Created session ${sess.id} and completed Stage 0 static audit.`);
    } catch (err) {
      setErrorMsg(err instanceof Error ? err.message : String(err));
    } finally {
      setBusyLabel(null);
    }
  }

  async function handleUpdateConfig(patch: {
    target_bracket?: number;
    locked_cards?: string[];
    engine?: 'cr';
  }) {
    if (!readyId || busyLabel !== null) return;
    setErrorMsg(null);
    setBusyLabel('Updating session configuration…');
    try {
      const updated = await writeSession<RefineSession>(readyId, 'config', patch);
      upsertSession(updated, readyId);
    } catch (err) {
      setErrorMsg(err instanceof Error ? err.message : String(err));
    } finally {
      setBusyLabel(null);
    }
  }

  async function handleRunStage(stage: 0 | 1 | 2 | 3) {
    if (!readyId || busyLabel !== null) return;
    setErrorMsg(null);
    setInfoMsg(null);
    const labels: Record<number, string> = {
      0: 'Running Stage 0 static & bracket audit…',
      1: `Running Stage 1 goldfish Monte Carlo (${stage1Games} games)…`,
      2: `Running Stage 2 Fourtop 4-player heuristic pod (${stage2Games} games on Cr_engine)…`,
      3: `Running Stage 3 Fourtop 4-player ${stage3UseSparky ? `Sparky (${model})` : 'heuristic dry-run'} pod (${stage3Games} games)…`,
    };
    setBusyLabel(labels[stage]);
    try {
      const body: Record<string, unknown> = { stage };
      if (stage === 1) body.num_games = stage1Games;
      if (stage === 2) body.num_games = stage2Games;
      if (stage === 3) {
        body.num_games = stage3Games;
        body.use_sparky = stage3UseSparky;
      }
      const updated = await writeSession<RefineSession>(readyId, 'run', body);
      upsertSession(updated, readyId);
      setInfoMsg(`Completed Stage ${stage}.`);
    } catch (err) {
      setErrorMsg(err instanceof Error ? err.message : String(err));
    } finally {
      setBusyLabel(null);
    }
  }

  async function handlePropose(withLlm: boolean) {
    if (!readyId || busyLabel !== null) return;
    setErrorMsg(null);
    setInfoMsg(null);
    setBusyLabel(
      withLlm
        ? `Generating programmatic swaps + querying TensorFold (${model})…`
        : 'Generating catalog-grounded swap proposals & CRN goldfish deltas…',
    );
    try {
      const resp = await writeSession<{ session: RefineSession; llm_warning: string | null }>(
        readyId, 'propose', { max_swaps: 5, evaluate_deltas: true, delta_games: 200, with_llm: withLlm },
      );
      upsertSession(resp.session, readyId);
      if (resp.llm_warning) {
        setErrorMsg(`TensorFold LLM critique unavailable (${resp.llm_warning}); showing programmatic proposals.`);
      } else {
        setInfoMsg('Generated grounded swap proposals with Common-Random-Numbers deltas.');
      }
    } catch (err) {
      setErrorMsg(err instanceof Error ? err.message : String(err));
    } finally {
      setBusyLabel(null);
    }
  }

  async function handleAddCustomSwap() {
    if (!readyId || busyLabel !== null || !customCut.trim() || !customAdd.trim()) return;
    setErrorMsg(null);
    setBusyLabel('Validating & CRN-scoring custom swap…');
    try {
      const updated = await writeSession<RefineSession>(readyId, 'proposals', {
        cut: customCut.trim(),
        add: customAdd.trim(),
        reason: customReason.trim() || 'Human workbench swap',
        source: 'human',
        category: 'human',
        evaluate_delta: true,
      });
      upsertSession(updated, readyId);
      setCustomCut('');
      setCustomAdd('');
      setCustomReason('');
      setInfoMsg('Custom swap validated and added.');
    } catch (err) {
      setErrorMsg(err instanceof Error ? err.message : String(err));
    } finally {
      setBusyLabel(null);
    }
  }

  async function handleApplySelected() {
    if (!readyId || busyLabel !== null) return;
    const ids = proposalIds.filter(id => selectedIds[id]);
    if (ids.length === 0) return;
    setErrorMsg(null);
    setInfoMsg(null);
    setBusyLabel(`Applying ${ids.length} swap(s) & re-running Stage 0…`);
    try {
      const updated = await writeSession<RefineSession>(readyId, 'apply', { proposal_ids: ids });
      upsertSession(updated, readyId);
      setInfoMsg(`Created revision v${updated.current_version} and updated Stage 0 audit.`);
    } catch (err) {
      setErrorMsg(err instanceof Error ? err.message : String(err));
    } finally {
      setBusyLabel(null);
    }
  }

  const checkedCount = proposalIds.filter(id => selectedIds[id]).length;

  return (
    <div className="modal-backdrop" onClick={onClose}>
      <div className="modal-box refine-modal-box" onClick={(e) => e.stopPropagation()}>
        <div className="modal-header">
          <div>
            <h2 style={{ margin: 0 }}>Deck Refinement Workbench</h2>
            <div className="refine-subtitle">
              Multi-stage bracket targeting · Goldfish Monte Carlo → Fourtop Cr_engine → TensorFold ({model})
            </div>
          </div>
          <button aria-label="Close and lock workbench" onClick={onClose}>✕</button>
        </div>

        <div className="refine-layout">
          {/* Left Session Sidebar */}
          <aside className="refine-sidebar">
            <button
              className="primary"
              style={{ width: '100%', marginBottom: 10 }}
              disabled={busyLabel !== null}
              onClick={() => {
                setShowNewForm(true);
                setErrorMsg(null);
                setInfoMsg(null);
              }}
            >
              + New Refinement Session
            </button>
            <div className="refine-session-list">
              {sessions.map((s) => (
                <SessionItem
                  key={s.id}
                  session={s}
                  active={!showNewForm && s.id === activeId}
                  busy={busyLabel !== null}
                  onSelect={selectSession}
                  onDelete={handleDeleteSession}
                />
              ))}
              {sessions.length === 0 && (
                <div className="refine-empty-hint">No saved sessions yet. Create one to start hill-climbing.</div>
              )}
            </div>
          </aside>

          {/* Main Content */}
          <main className="refine-main">
            {busyLabel && <div className="refine-banner is-busy">{busyLabel}</div>}
            {errorMsg && <div className="refine-banner is-error">{errorMsg}</div>}
            {infoMsg && !errorMsg && <div className="refine-banner is-info">{infoMsg}</div>}

            {showNewForm || !selected ? (
              <div className="refine-new-form">
                <h3>Start a New Refinement Session</h3>
                <div className="refine-form-row">
                  <label>
                    <input
                      type="radio"
                      checked={newSource === 'preset'}
                      onChange={() => setNewSource('preset')}
                      disabled={presets.length === 0}
                    />{' '}
                    Playgroup / Repo Preset
                  </label>
                  <label>
                    <input
                      type="radio"
                      checked={newSource === 'paste'}
                      onChange={() => setNewSource('paste')}
                    />{' '}
                    Paste Decklist
                  </label>
                </div>

                {newSource === 'preset' ? (
                  <div className="form-field">
                    <label>Preset Deck</label>
                    <select value={newPresetId} onChange={(e) => setNewPresetId(e.target.value)}>
                      {presets.map((p) => (
                        <option key={p.id} value={p.id}>
                          {p.name} — {p.commander} ({p.source_label})
                        </option>
                      ))}
                    </select>
                  </div>
                ) : (
                  <>
                    <div className="form-field">
                      <label>Deck Name (optional)</label>
                      <input
                        type="text"
                        value={newDeckName}
                        onChange={(e) => setNewDeckName(e.target.value)}
                        placeholder="e.g., Prosper Bracket 2 Tune"
                      />
                    </div>
                    <div className="form-field">
                      <label>Decklist (Moxfield / Plain Text)</label>
                      <textarea
                        rows={8}
                        value={newDeckText}
                        onChange={(e) => setNewDeckText(e.target.value)}
                        placeholder={'Commander:\n1 Prosper, Tome-Bound\n\nDeck:\n1 Sol Ring\n...'}
                      />
                    </div>
                  </>
                )}

                <div className="refine-form-grid">
                  <div className="form-field">
                    <label>Target Commander Bracket</label>
                    <select
                      value={newTargetBracket}
                      onChange={(e) => setNewTargetBracket(Number(e.target.value))}
                    >
                      <option value={1}>Bracket 1 — Exhibition (~9+ turns, 0 GC)</option>
                      <option value={2}>Bracket 2 — Battlecruiser (~8+ turns, 0 GC)</option>
                      <option value={3}>Bracket 3 — Clash (~6–7 turns, ≤3 GC, 0 Fast Mana, no 2-card combos)</option>
                      <option value={4}>Bracket 4 — High-Power (~5+ turns, ≤6 GC, ≤3 Fast Mana, no MLD)</option>
                      <option value={5}>Bracket 5 — Unlimited (cEDH / no restrictions)</option>
                    </select>
                  </div>
                  <div className="form-field">
                    <label>Fourtop Pod Engine</label>
                    <select
                      value={newEngine}
                      onChange={(e) => setNewEngine(e.target.value as 'cr')}
                    >
                      <option value="cr">Cr_engine (Full Comprehensive Rules)</option>
                    </select>
                  </div>
                </div>

                <div className="form-field">
                  <label>Locked / Core Theme Cards (comma or newline separated — optimizer will never cut these)</label>
                  <input
                    type="text"
                    value={newLockedText}
                    onChange={(e) => setNewLockedText(e.target.value)}
                    placeholder="e.g., Marionette Master, Revel in Riches"
                  />
                </div>

                <div style={{ display: 'flex', gap: 8, marginTop: 10 }}>
                  <button
                    className="primary"
                    disabled={
                      busyLabel !== null ||
                      (newSource === 'paste' && !newDeckText.trim()) ||
                      (newSource === 'preset' && !newPresetId)
                    }
                    onClick={() => void handleCreateSession()}
                  >
                    Create Session & Run Stage 0
                  </button>
                  {selected && (
                    <button disabled={busyLabel !== null} onClick={() => setShowNewForm(false)}>Cancel</button>
                  )}
                </div>
              </div>
            ) : failed ? (
              <div role="alert" className="refine-banner is-error">
                Could not load session {failed.id}. {failed.message}{' '}
                <button disabled={busyLabel !== null} onClick={() => selectSession(failed.id)}>Retry</button>
              </div>
            ) : !activeSession || !activeRev ? (
              !busyLabel && <div role="status" className="refine-banner is-busy">Loading session {activeId}…</div>
            ) : (
              <>
                {/* Active Session Header */}
                <div className="refine-session-header">
                  <div>
                    <h3 style={{ margin: 0 }}>
                      {activeSession.deck_name}{' '}
                      <span className="refine-version-pill">v{activeRev.version}</span>
                    </h3>
                    <div className="refine-header-controls">
                      <label>
                        Target:{' '}
                        <select
                          value={tierToInt(activeSession.target_bracket)}
                          disabled={busyLabel !== null}
                          onChange={(e) =>
                            void handleUpdateConfig({ target_bracket: Number(e.target.value) })
                          }
                        >
                          <option value={1}>B1 Exhibition</option>
                          <option value={2}>B2 Battlecruiser</option>
                          <option value={3}>B3 Clash</option>
                          <option value={4}>B4 High-Power</option>
                          <option value={5}>B5 Unlimited</option>
                        </select>
                      </label>
                      <label>
                        Engine:{' '}
                        <select
                          value="cr"
                          disabled={busyLabel !== null}
                          onChange={(e) =>
                            void handleUpdateConfig({ engine: e.target.value as 'cr' })
                          }
                        >
                          <option value="cr">Cr_engine</option>
                        </select>
                      </label>
                    </div>
                  </div>
                  <div className="refine-header-actions">
                    <button
                      disabled={busyLabel !== null}
                      onClick={() => {
                        const current = store.revision();
                        if (current) {
                          void copyDecklist(current.deck_text, current.version, copyRequest, setInfoMsg, setErrorMsg);
                        }
                      }}
                    >
                      Copy List
                    </button>
                    {onLoadDeckIntoSeat && (
                      <button
                        className="primary"
                        disabled={busyLabel !== null}
                        onClick={() => {
                          const current = store.revision();
                          if (!current) return;
                          onLoadDeckIntoSeat(current.deck_text);
                          onClose();
                        }}
                      >
                        Load v{activeRev.version} Into Seat
                      </button>
                    )}
                  </div>
                </div>

                {/* Locked Cards Bar */}
                <div className="refine-locked-bar">
                  <span className="refine-locked-label">Locked Cards:</span>
                  {activeSession.locked_cards.map((card) => (
                    <span key={card} className="refine-lock-chip">
                      🔒 {card}
                      <button
                        type="button"
                        disabled={busyLabel !== null}
                        onClick={() => updateLocks(cards => cards.filter(c => c !== card))}
                      >
                        ×
                      </button>
                    </span>
                  ))}
                  <form
                    style={{ display: 'inline-flex', gap: 4 }}
                    onSubmit={(e) => {
                      e.preventDefault();
                      if (busyLabel !== null) return;
                      const v = lockInput.trim();
                      if (!v) return;
                      updateLocks(cards => [...cards, v]);
                      setLockInput('');
                    }}
                  >
                    <input
                      type="text"
                      className="refine-lock-input"
                      disabled={busyLabel !== null}
                      value={lockInput}
                      onChange={(e) => setLockInput(e.target.value)}
                      placeholder="+ Lock card…"
                    />
                  </form>
                </div>

                {/* 4-Stage Funnel Grid */}
                <div className="refine-stage-grid">
                  {/* Stage 0 */}
                  <section className="refine-stage-card">
                    <div className="refine-stage-top">
                      <strong>Stage 0 · Static & Bracket</strong>
                      {activeRev.stage_0 && (
                        <span className={`refine-status-pill ${statusClass(activeRev.stage_0.status)}`}>
                          {statusLabel(activeRev.stage_0.status)}
                        </span>
                      )}
                    </div>
                    {activeRev.stage_0 ? (
                      <div className="refine-stage-metrics">
                        <div>
                          Est:{' '}
                          <span className={`bracket-badge b${tierToInt(activeRev.stage_0.bracket.estimated_bracket)}`}>
                            {formatBracketLabel(activeRev.stage_0.bracket.estimated_bracket)}
                          </span>{' '}
                          · Floor <strong>{formatBracketLabel(activeRev.stage_0.bracket.minimum_bracket)}</strong> · Score{' '}
                          <strong>{activeRev.stage_0.bracket.power_score.toFixed(1)}</strong>
                        </div>
                        <div>
                          Lands {activeRev.stage_0.bracket.metrics.lands} · Ramp{' '}
                          {activeRev.stage_0.bracket.metrics.ramp_count} · Draw{' '}
                          {activeRev.stage_0.bracket.metrics.card_draw_count} · Int{' '}
                          {activeRev.stage_0.bracket.metrics.interaction_count} · CMC{' '}
                          {activeRev.stage_0.bracket.metrics.avg_nonland_cmc.toFixed(2)}
                        </div>
                        <div>
                          Catalog: <strong>{pct(activeRev.stage_0.catalog_audit.coverage_rate)}</strong> · CR-DSL:{' '}
                          <strong>
                            {activeRev.stage_0.dsl_coverage.unique_full}/
                            {activeRev.stage_0.dsl_coverage.unique_cards}
                          </strong>{' '}
                          full ({activeRev.stage_0.dsl_coverage.unique_fallback} fallback)
                        </div>
                        {activeRev.stage_0.diagnostics.length > 0 && (
                          <ul className="refine-diag-list">
                            {activeRev.stage_0.diagnostics.slice(0, 3).map((d, i) => (
                              <li key={i}>{d}</li>
                            ))}
                          </ul>
                        )}
                      </div>
                    ) : (
                      <div className="refine-empty-hint">Not run yet.</div>
                    )}
                    <div className="refine-stage-actions">
                      <button disabled={busyLabel !== null} onClick={() => void handleRunStage(0)}>
                        Run Stage 0
                      </button>
                    </div>
                  </section>

                  {/* Stage 1 */}
                  <section className="refine-stage-card">
                    <div className="refine-stage-top">
                      <strong>Stage 1 · Goldfish Monte Carlo</strong>
                      {activeRev.stage_1 && (
                        <span className={`refine-status-pill ${statusClass(activeRev.stage_1.status)}`}>
                          {statusLabel(activeRev.stage_1.status)}
                        </span>
                      )}
                    </div>
                    {activeRev.stage_1 ? (
                      <div className="refine-stage-metrics">
                        <div>
                          Keep-7: <strong>{pct(activeRev.stage_1.keep_opening_seven_rate)}</strong> · Avg Mull:{' '}
                          <strong>{activeRev.stage_1.avg_mulligans.toFixed(2)}</strong>
                        </div>
                        <div>
                          T3 Mana: <strong>{(activeRev.stage_1.turn_3_mana_mean ?? 0).toFixed(2)}</strong> · T5 Mana:{' '}
                          <strong>{(activeRev.stage_1.turn_5_mana_mean ?? 0).toFixed(2)}</strong>
                        </div>
                        <div>
                          Cmdr Cast: <strong>{pct(activeRev.stage_1.commander_cast_rate)}</strong> (T
                          {activeRev.stage_1.commander_cast_turn_mean?.toFixed(2) ?? '?'}) · Est{' '}
                          <strong>{tierLabel(activeRev.stage_1.bracket_with_velocity.estimated_bracket)}</strong>
                        </div>
                        {activeRev.stage_1.diagnostics.length > 0 && (
                          <ul className="refine-diag-list">
                            {activeRev.stage_1.diagnostics.slice(0, 3).map((d, i) => (
                              <li key={i}>{d}</li>
                            ))}
                          </ul>
                        )}
                      </div>
                    ) : (
                      <div className="refine-empty-hint">Run solitaire Monte Carlo to check curve & velocity.</div>
                    )}
                    <div className="refine-stage-actions">
                      <select
                        value={stage1Games}
                        onChange={(e) => setStage1Games(Number(e.target.value))}
                        disabled={busyLabel !== null}
                      >
                        <option value={500}>500 games</option>
                        <option value={1000}>1,000 games</option>
                        <option value={2000}>2,000 games</option>
                      </select>
                      <button
                        className="primary"
                        disabled={busyLabel !== null}
                        onClick={() => void handleRunStage(1)}
                      >
                        Run Stage 1
                      </button>
                    </div>
                  </section>

                  {/* Stage 2 */}
                  <section className="refine-stage-card">
                    <div className="refine-stage-top">
                      <strong>Stage 2 · Fourtop 4p Heuristic</strong>
                      {activeRev.stage_2 && (
                        <span className={`refine-status-pill ${statusClass(activeRev.stage_2.status)}`}>
                          {statusLabel(activeRev.stage_2.status)}
                        </span>
                      )}
                    </div>
                    {activeRev.stage_2 ? (
                      <div className="refine-stage-metrics">
                        <div>
                          Decisive Win: <strong>{pct(activeRev.stage_2.decisive_win_rate)}</strong> (95% CI{' '}
                          {pct(activeRev.stage_2.ci95_low)}–{pct(activeRev.stage_2.ci95_high)})
                        </div>
                        <div>
                          {activeRev.stage_2.candidate_wins}/{activeRev.stage_2.games_played} wins ·{' '}
                          {activeRev.stage_2.draws} draws · {activeRev.stage_2.avg_turns.toFixed(1)} avg turns
                        </div>
                        <div>Pod: {activeRev.stage_2.benchmark_pod_label}</div>
                        {activeRev.stage_2.diagnostics.length > 0 && (
                          <ul className="refine-diag-list">
                            {activeRev.stage_2.diagnostics.slice(0, 3).map((d, i) => (
                              <li key={i}>{d}</li>
                            ))}
                          </ul>
                        )}
                      </div>
                    ) : (
                      <div className="refine-empty-hint">
                        Test in a 4-player seat-rotated pod against benchmark decks.
                      </div>
                    )}
                    <div className="refine-stage-actions">
                      <select
                        value={stage2Games}
                        onChange={(e) => setStage2Games(Number(e.target.value))}
                        disabled={busyLabel !== null}
                      >
                        <option value={12}>12 games</option>
                        <option value={24}>24 games</option>
                        <option value={40}>40 games</option>
                        <option value={100}>100 games</option>
                      </select>
                      <button
                        className="primary"
                        disabled={busyLabel !== null}
                        onClick={() => void handleRunStage(2)}
                      >
                        Run Stage 2
                      </button>
                    </div>
                  </section>

                  {/* Stage 3 */}
                  <section className="refine-stage-card">
                    <div className="refine-stage-top">
                      <strong>Stage 3 · Fourtop 4p LLM Pod</strong>
                      {activeRev.stage_3 && (
                        <span className={`refine-status-pill ${statusClass(activeRev.stage_3.status)}`}>
                          {statusLabel(activeRev.stage_3.status)}
                        </span>
                      )}
                    </div>
                    {activeRev.stage_3 ? (
                      <div className="refine-stage-metrics">
                        <div>
                          Mode: <strong>{activeRev.stage_3.pilot_mode}</strong> ({activeRev.stage_3.model})
                        </div>
                        <div>
                          Wins: {activeRev.stage_3.candidate_wins}/{activeRev.stage_3.games_played} · Talk{' '}
                          {activeRev.stage_3.avg_utterances_per_game.toFixed(1)}/g · Deals{' '}
                          {activeRev.stage_3.deals_agreed} (honored {activeRev.stage_3.deals_honored})
                        </div>
                        {activeRev.stage_3.dead_cards.length > 0 && (
                          <div>
                            Stranded:{' '}
                            {activeRev.stage_3.dead_cards
                              .slice(0, 4)
                              .map((c) => `${c.card_name} (${c.times_stranded}x)`)
                              .join(', ')}
                          </div>
                        )}
                        {activeRev.stage_3.sample_transcript_lines.length > 0 && (
                          <button
                            type="button"
                            className="refine-link-btn"
                            onClick={() => setShowTranscript((v) => !v)}
                          >
                            {showTranscript ? 'Hide Sample Transcript' : 'View Sample Transcript'}
                          </button>
                        )}
                      </div>
                    ) : (
                      <div className="refine-empty-hint">
                        Playtest with 4 distinct LLM personas ({model} on TensorFold).
                      </div>
                    )}
                    <div className="refine-stage-actions">
                      <select
                        value={stage3Games}
                        onChange={(e) => setStage3Games(Number(e.target.value))}
                        disabled={busyLabel !== null}
                      >
                        <option value={2}>2 games</option>
                        <option value={4}>4 games</option>
                      </select>
                      <label className="refine-checkbox-inline">
                        <input
                          type="checkbox"
                          checked={stage3UseSparky}
                          onChange={(e) => setStage3UseSparky(e.target.checked)}
                          disabled={busyLabel !== null}
                        />
                        Sparky
                      </label>
                      <button
                        className="primary"
                        disabled={busyLabel !== null}
                        onClick={() => void handleRunStage(3)}
                      >
                        Run Stage 3
                      </button>
                    </div>
                  </section>
                </div>

                {showTranscript && activeRev.stage_3 && (
                  <pre className="refine-transcript">
                    {activeRev.stage_3.sample_transcript_lines.join('\n')}
                  </pre>
                )}

                {activeRev.llm_critique && (
                  <div className="refine-critique-box">
                    <strong>Sparky LLM Critique:</strong> {activeRev.llm_critique}
                  </div>
                )}

                {/* Swap Proposals & Diff Review */}
                <section className="refine-proposals-section">
                  <div className="refine-proposals-header">
                    <h4 style={{ margin: 0 }}>
                      Proposed Swaps ({activeRev.proposals.length})
                    </h4>
                    <div style={{ display: 'flex', gap: 6, flexWrap: 'wrap' }}>
                      <button disabled={busyLabel !== null} onClick={() => void handlePropose(false)}>
                        Propose Swaps
                      </button>
                      <button disabled={busyLabel !== null} onClick={() => void handlePropose(true)}>
                        Propose + Sparky Critique
                      </button>
                      <button
                        className="primary"
                        disabled={busyLabel !== null || checkedCount === 0}
                        onClick={() => void handleApplySelected()}
                      >
                        Apply {checkedCount} Swap{checkedCount === 1 ? '' : 's'} → v{activeRev.version + 1}
                      </button>
                    </div>
                  </div>

                  {activeRev.proposals.length === 0 ? (
                    <div className="refine-empty-hint" style={{ padding: '8px 0' }}>
                      Click <strong>Propose Swaps</strong> (or add a custom swap below) to review catalog-grounded diffs with projected Bracket & Goldfish deltas.
                    </div>
                  ) : (
                    <div className="refine-proposal-list">
                      {activeRev.proposals.map((p) => (
                        <label key={p.id} className="refine-proposal-row">
                          <input
                            type="checkbox"
                            checked={Boolean(selectedIds[p.id])}
                            onChange={(e) =>
                              setSelectedIds((prev) => ({ ...prev, [p.id]: e.target.checked }))
                            }
                          />
                          <div className="refine-proposal-body">
                            <div className="refine-proposal-top">
                              <span className="refine-cut">− {p.cut}</span>
                              <span>→</span>
                              <span className="refine-add">+ {p.add}</span>
                              <span className="refine-tag">{p.category}</span>
                              <span className="refine-tag">{p.source}</span>
                            </div>
                            <div className="refine-proposal-reason">{p.reason}</div>
                            {p.delta && (
                              <div className="refine-delta-pills">
                                <span>
                                  Est {tierLabel(p.delta.bracket_before)}→{tierLabel(p.delta.bracket_after)}
                                </span>
                                <span>
                                  Score {p.delta.power_score_before.toFixed(1)}→{p.delta.power_score_after.toFixed(1)}
                                </span>
                                <span>Keep7 {signedPct(p.delta.keep_rate_delta)}</span>
                                <span>T3m {signedNum(p.delta.turn_3_mana_delta)}</span>
                                <span>CMC {signedNum(p.delta.avg_cmc_delta)}</span>
                              </div>
                            )}
                          </div>
                        </label>
                      ))}
                    </div>
                  )}

                  {/* Manual Custom Swap Form */}
                  <div className="refine-custom-swap">
                    <input
                      type="text"
                      placeholder="Cut card…"
                      value={customCut}
                      onChange={(e) => setCustomCut(e.target.value)}
                    />
                    <input
                      type="text"
                      placeholder="Add card…"
                      value={customAdd}
                      onChange={(e) => setCustomAdd(e.target.value)}
                    />
                    <input
                      type="text"
                      placeholder="Reason (optional)…"
                      value={customReason}
                      onChange={(e) => setCustomReason(e.target.value)}
                    />
                    <button
                      disabled={busyLabel !== null || !customCut.trim() || !customAdd.trim()}
                      onClick={() => void handleAddCustomSwap()}
                    >
                      + Validate & Add
                    </button>
                  </div>
                </section>

                {/* Revision History */}
                {activeSession.revisions.length > 1 && (
                  <div className="refine-history-block">
                    <button
                      type="button"
                      className="refine-link-btn"
                      onClick={() => setShowHistory((v) => !v)}
                    >
                      {showHistory
                        ? 'Hide Revision History'
                        : `Revision History (${activeSession.revisions.length} versions)`}
                    </button>
                    {showHistory && (
                      <ul className="refine-history-list">
                        {activeSession.revisions.map((r) => (
                          <li key={r.version}>
                            <strong>v{r.version}</strong> — {r.note}
                          </li>
                        ))}
                      </ul>
                    )}
                  </div>
                )}
              </>
            )}
          </main>
        </div>
      </div>
    </div>
  );
};
