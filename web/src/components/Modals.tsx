import React, { useEffect, useState } from 'react';
import {
  BotDeckSource,
  BotEngineName,
  BotPersonaName,
  BotPresetDeck,
  CardRef,
  Command,
  DeckBracketSummary,
  DeckCoverageSummary,
  LibraryView,
  PlayerView,
  QueuedBotConfig,
  Seat,
  VisibleObject,
  cmd,
  makeTokenCardRef,
  resolveCard,
} from '../protocol';
import { CardCoverageWidget, CompileJobState } from './CardCoverageWidget';
import { RulesDetails } from './RulesStatus';
import { CardTile } from './CardTile';
import { tableStore } from '../store/tableStore';

interface DeckImportModalProps {
  onClose: () => void;
  onImport: (text: string, shuffleAndDraw: boolean) => void;
  importStatus: {
    loading: boolean;
    importedCards?: number;
    warnings?: string[];
    bracket?: DeckBracketSummary | null;
    coverage?: DeckCoverageSummary | null;
  };
  compileState: CompileJobState;
  onCompileMissing: (opts: {
    compileCatalog: boolean;
    compileRules: boolean;
    targetSeat?: Seat | null;
  }) => void;
  onRequestEngineUpgrade?: (opts: { targetSeat?: Seat | null }) => void;
  upgradeRequesting?: boolean;
  compileDisabledReason?: string | null;
}

export const DeckImportModal: React.FC<DeckImportModalProps> = ({
  onClose,
  onImport,
  importStatus,
  compileState,
  onCompileMissing,
  onRequestEngineUpgrade,
  upgradeRequesting = false,
  compileDisabledReason,
}) => {
  const [text, setText] = useState('');
  const [shuffleDraw, setShuffleDraw] = useState(true);

  return (
    <div className="modal-backdrop" onClick={onClose}>
      <div className="modal-box" onClick={(e) => e.stopPropagation()}>
        <div className="modal-header">
          <h2>Import Decklist</h2>
          <button onClick={onClose}>✕</button>
        </div>
        <div className="modal-body">
          <div className="form-field">
            <label>Paste Moxfield, Archidekt, or plain-text Commander decklist:</label>
            <textarea
              rows={13}
              value={text}
              onChange={(e) => setText(e.target.value)}
              placeholder={'Commander:\n1 Aesi, Tyrant of Gyre Strait\n\nDeck:\n1 Sol Ring\n1 Command Tower\n12 Forest\n10 Island'}
            />
          </div>
          <label style={{ display: 'flex', alignItems: 'center', gap: 8, cursor: 'pointer' }}>
            <input
              type="checkbox"
              checked={shuffleDraw}
              onChange={(e) => setShuffleDraw(e.target.checked)}
            />
            Shuffle library and draw opening hand of 7
          </label>
          {importStatus.importedCards !== undefined && (
            <div style={{ marginTop: 10, color: 'var(--sig-celadon-ink)', fontWeight: 700 }}>
              Loaded {importStatus.importedCards} cards into your seat!
            </div>
          )}
          {importStatus.bracket && (
            <div className="bracket-import-card">
              <div className="bracket-import-header">
                <span className={`bracket-badge b${importStatus.bracket.estimated_bracket}`}>
                  {importStatus.bracket.short_label} · {importStatus.bracket.tier_name}
                </span>
                <span className="bracket-meta">
                  Expected pace: {importStatus.bracket.expected_turns}
                  {importStatus.bracket.minimum_bracket !== importStatus.bracket.estimated_bracket
                    ? ` · Floor B${importStatus.bracket.minimum_bracket}`
                    : ''}
                </span>
              </div>
              <div className="bracket-import-details">
                <div>
                  <strong>Game Changers ({importStatus.bracket.game_changers.length}):</strong>{' '}
                  {importStatus.bracket.game_changers.length > 0
                    ? importStatus.bracket.game_changers.join(', ')
                    : 'None'}
                </div>
                {importStatus.bracket.permanent_fast_mana_game_changers &&
                  importStatus.bracket.permanent_fast_mana_game_changers.length > 0 && (
                    <div>
                      <strong>
                        Permanent Fast Mana (
                        {importStatus.bracket.permanent_fast_mana_game_changers.length}):
                      </strong>{' '}
                      {importStatus.bracket.permanent_fast_mana_game_changers.join(', ')}
                    </div>
                  )}
                {importStatus.bracket.mass_land_denial.length > 0 && (
                  <div>
                    <strong>Mass Land Denial:</strong>{' '}
                    {importStatus.bracket.mass_land_denial.join(', ')}
                  </div>
                )}
                {importStatus.bracket.extra_turns.length > 0 && (
                  <div>
                    <strong>
                      Extra Turns ({importStatus.bracket.extra_turns.length}
                      {importStatus.bracket.extra_turn_chaining ? ', chaining' : ''}):
                    </strong>{' '}
                    {importStatus.bracket.extra_turns.join(', ')}
                  </div>
                )}
                {importStatus.bracket.two_card_combos.length > 0 && (
                  <div>
                    <strong>2-Card Combos ({importStatus.bracket.two_card_combos.length}):</strong>{' '}
                    {importStatus.bracket.two_card_combos.join('; ')}
                  </div>
                )}
                {importStatus.bracket.downgrade_suggestions.length > 0 && (
                  <div className="bracket-downgrade-hint">
                    {importStatus.bracket.downgrade_suggestions[0]}
                  </div>
                )}
              </div>
            </div>
          )}
          {importStatus.coverage && (
            <CardCoverageWidget
              coverage={importStatus.coverage}
              compileState={compileState}
              onCompileMissing={onCompileMissing}
              onRequestEngineUpgrade={onRequestEngineUpgrade}
              upgradeRequesting={upgradeRequesting}
              targetSeat={null}
              disabledReason={importStatus.loading ? 'Importing deck…' : compileDisabledReason}
            />
          )}
          {importStatus.warnings && importStatus.warnings.length > 0 && (
            <div className="warning-box">
              <strong>Warnings ({importStatus.warnings.length}):</strong>
              <ul style={{ margin: '4px 0 0', paddingLeft: 18 }}>
                {importStatus.warnings.slice(0, 12).map((w, i) => (
                  <li key={i}>{w}</li>
                ))}
              </ul>
            </div>
          )}
        </div>
        <div className="modal-footer">
          <button onClick={onClose}>Close</button>
          <button
            className="primary"
            disabled={importStatus.loading || !text.trim()}
            onClick={() => onImport(text, shuffleDraw)}
          >
            {importStatus.loading ? 'Resolving cards…' : 'Import Deck'}
          </button>
        </div>
      </div>
    </div>
  );
};

interface TokenCreatorModalProps {
  onClose: () => void;
  onCreate: (card: CardRef, count: number) => void;
}

const TOKEN_PRESETS = [
  { name: 'Treasure', type_line: 'Token Artifact — Treasure', oracle_text: '{T}, Sacrifice: Add one mana of any color.', power: '', toughness: '' },
  { name: 'Food', type_line: 'Token Artifact — Food', oracle_text: '{2}, {T}, Sacrifice: You gain 3 life.', power: '', toughness: '' },
  { name: 'Clue', type_line: 'Token Artifact — Clue', oracle_text: '{2}, Sacrifice: Draw a card.', power: '', toughness: '' },
  { name: 'Soldier', type_line: 'Token Creature — Soldier', oracle_text: '', power: '1', toughness: '1' },
  { name: 'Zombie', type_line: 'Token Creature — Zombie', oracle_text: '', power: '2', toughness: '2' },
  { name: 'Beast', type_line: 'Token Creature — Beast', oracle_text: '', power: '3', toughness: '3' },
  { name: 'Saproling', type_line: 'Token Creature — Saproling', oracle_text: '', power: '1', toughness: '1' },
  { name: 'Elf Warrior', type_line: 'Token Creature — Elf Warrior', oracle_text: '', power: '1', toughness: '1' },
  { name: 'Goblin', type_line: 'Token Creature — Goblin', oracle_text: '', power: '1', toughness: '1' },
  { name: 'Spirit', type_line: 'Token Creature — Spirit', oracle_text: 'Flying', power: '1', toughness: '1' },
];

export const TokenCreatorModal: React.FC<TokenCreatorModalProps> = ({ onClose, onCreate }) => {
  const [name, setName] = useState('Treasure');
  const [typeLine, setTypeLine] = useState('Token Artifact — Treasure');
  const [power, setPower] = useState('');
  const [toughness, setToughness] = useState('');
  const [oracleText, setOracleText] = useState('{T}, Sacrifice: Add one mana of any color.');
  const [count, setCount] = useState(1);

  return (
    <div className="modal-backdrop" onClick={onClose}>
      <div className="modal-box" onClick={(e) => e.stopPropagation()}>
        <div className="modal-header">
          <h2>Create Token</h2>
          <button onClick={onClose}>✕</button>
        </div>
        <div className="modal-body">
          <div className="modal-muted-note" style={{ marginBottom: 6 }}>Quick Presets:</div>
          <div className="preset-row">
            {TOKEN_PRESETS.map((p) => (
              <button
                key={p.name}
                onClick={() => {
                  setName(p.name);
                  setTypeLine(p.type_line);
                  setPower(p.power);
                  setToughness(p.toughness);
                  setOracleText(p.oracle_text);
                }}
              >
                {p.name} {p.power && p.toughness ? `${p.power}/${p.toughness}` : ''}
              </button>
            ))}
          </div>
          <div className="form-field">
            <label>Name</label>
            <input value={name} onChange={(e) => setName(e.target.value)} />
          </div>
          <div className="form-field">
            <label>Type Line</label>
            <input value={typeLine} onChange={(e) => setTypeLine(e.target.value)} />
          </div>
          <div className="form-row">
            <div className="form-field" style={{ flex: 1 }}>
              <label>Power (optional)</label>
              <input value={power} onChange={(e) => setPower(e.target.value)} placeholder="e.g. 2" />
            </div>
            <div className="form-field" style={{ flex: 1 }}>
              <label>Toughness (optional)</label>
              <input value={toughness} onChange={(e) => setToughness(e.target.value)} placeholder="e.g. 2" />
            </div>
            <div className="form-field" style={{ width: 90 }}>
              <label>Count</label>
              <input
                type="number"
                min={1}
                max={25}
                value={count}
                onChange={(e) => setCount(Math.max(1, parseInt(e.target.value || '1', 10)))}
              />
            </div>
          </div>
          <div className="form-field">
            <label>Rules Text / Abilities</label>
            <textarea rows={3} value={oracleText} onChange={(e) => setOracleText(e.target.value)} />
          </div>
        </div>
        <div className="modal-footer">
          <button onClick={onClose}>Cancel</button>
          <button
            className="primary"
            disabled={!name.trim()}
            onClick={() => {
              onCreate(
                makeTokenCardRef({
                  name: name.trim(),
                  type_line: typeLine.trim() || 'Token',
                  oracle_text: oracleText.trim(),
                  power,
                  toughness,
                }),
                count,
              );
              onClose();
            }}
          >
            Create {count > 1 ? `${count} Tokens` : 'Token'}
          </button>
        </div>
      </div>
    </div>
  );
};

interface StackPlaceholderModalProps {
  onClose: () => void;
  onAdd: (label: string) => void;
}

export const StackPlaceholderModal: React.FC<StackPlaceholderModalProps> = ({ onClose, onAdd }) => {
  const [label, setLabel] = useState('');
  const quick = ['Triggered ability', 'Activated ability', 'ETB trigger', 'Death trigger', 'Upkeep trigger'];
  return (
    <div className="modal-backdrop" onClick={onClose}>
      <div className="modal-box" style={{ width: 460 }} onClick={(e) => e.stopPropagation()}>
        <div className="modal-header">
          <h2>Add Ability / Trigger to Stack</h2>
          <button onClick={onClose}>✕</button>
        </div>
        <div className="modal-body">
          <div className="preset-row">
            {quick.map((q) => (
              <button key={q} onClick={() => setLabel(q)}>
                {q}
              </button>
            ))}
          </div>
          <div className="form-field">
            <label>Ability / Trigger description</label>
            <input
              autoFocus
              value={label}
              onChange={(e) => setLabel(e.target.value)}
              placeholder="e.g. Rhystic Study trigger, Boseiju channel, Fetchland crack"
              onKeyDown={(e) => {
                if (e.key === 'Enter' && label.trim()) {
                  onAdd(label.trim());
                  onClose();
                }
              }}
            />
          </div>
        </div>
        <div className="modal-footer">
          <button onClick={onClose}>Cancel</button>
          <button
            className="primary"
            disabled={!label.trim()}
            onClick={() => {
              onAdd(label.trim());
              onClose();
            }}
          >
            Put on Stack
          </button>
        </div>
      </div>
    </div>
  );
};

interface PileViewerModalProps {
  title: string;
  objects: VisibleObject[];
  catalog: ReadonlyMap<number, CardRef>;
  mySeat: Seat | null;
  isRulesActive?: boolean;
  playableCardIds?: ReadonlySet<number>;
  legalTargetObjectIds?: ReadonlySet<number>;
  onPickTargetObject: (id: number) => void;
  onRulesCardClick?: (obj: VisibleObject, card: CardRef | null, isPlayable: boolean) => void;
  onClose: () => void;
  onCommand: (c: Command) => number | void;
}

export const PileViewerModal: React.FC<PileViewerModalProps> = ({
  title,
  objects,
  catalog,
  mySeat,
  isRulesActive = false,
  playableCardIds,
  legalTargetObjectIds,
  onPickTargetObject,
  onRulesCardClick,
  onClose,
  onCommand,
}) => {
  const [filter, setFilter] = useState('');
  useEffect(() => () => tableStore.setHovered(null), []);
  const filtered = objects.filter((o) => {
    if (!filter.trim()) return true;
    const q = filter.toLowerCase();
    const card = resolveCard(o, catalog);
    return (
      (card?.name.toLowerCase().includes(q) ?? false) ||
      (card?.type_line.toLowerCase().includes(q) ?? false)
    );
  });

  return (
    <div className="modal-backdrop" onClick={onClose}>
      <div className="modal-box" style={{ width: 760 }} onClick={(e) => e.stopPropagation()}>
        <div className="modal-header">
          <h2>
            {title} ({objects.length})
          </h2>
          <button onClick={onClose}>✕</button>
        </div>
        <div className="modal-body">
          <div className="form-field">
            <input
              value={filter}
              onChange={(e) => setFilter(e.target.value)}
              placeholder="Filter by card name or type…"
            />
          </div>
          {filtered.length === 0 ? (
            <div className="modal-muted-note" style={{ padding: 16 }}>No cards here.</div>
          ) : (
            <div className="pile-grid">
              {filtered.map((obj) => {
                const card = resolveCard(obj, catalog);
                const target = legalTargetObjectIds?.has(obj.id);
                return (
                  <div key={obj.id} className="pile-card-item">
                    <CardTile obj={obj} card={card} catalog={catalog} size="normal" enableSpringTap={false} />
                    <div style={{ fontSize: 11, fontWeight: 600, textAlign: 'center' }}>
                      {obj.face_down && !card ? 'Face-down card' : card?.name}
                    </div>
                    {mySeat !== null && isRulesActive && (target || playableCardIds?.has(obj.id)) && (
                      <div className="pile-card-actions">
                        <button
                          className="primary"
                          onClick={() => {
                            if (target) onPickTargetObject(obj.id);
                            else onRulesCardClick?.(obj, card, true);
                            onClose();
                          }}
                        >
                          {target ? 'Choose target' : obj.zone[0] === 'Battlefield' ? 'Activate' : 'Cast (CR)'}
                        </button>
                      </div>
                    )}
                    {mySeat !== null && !isRulesActive && (
                      <div className="pile-card-actions">
                        <button
                          onClick={() =>
                            onCommand(
                              cmd.moveObject(obj.id, ['Battlefield', { seat: mySeat, position: null }], false),
                            )
                          }
                        >
                          Field
                        </button>
                        <button onClick={() => onCommand(cmd.moveObject(obj.id, ['Hand', obj.owner]))}>
                          Hand
                        </button>
                        <button onClick={() => onCommand(cmd.cast(obj.id))}>Cast</button>
                        <button onClick={() => onCommand(cmd.moveObject(obj.id, ['Exile', obj.owner]))}>
                          Exile
                        </button>
                        <button onClick={() => onCommand(cmd.moveObject(obj.id, ['Graveyard', obj.owner]))}>
                          GY
                        </button>
                        <button onClick={() => onCommand(cmd.moveObject(obj.id, ['Library_top', obj.owner]))}>
                          Top
                        </button>
                        <button onClick={() => onCommand(cmd.moveObject(obj.id, ['Library_bottom', obj.owner]))}>
                          Bot
                        </button>
                      </div>
                    )}
                  </div>
                );
              })}
            </div>
          )}
        </div>
        <div className="modal-footer">
          <button onClick={onClose}>Close</button>
        </div>
      </div>
    </div>
  );
};

interface LibraryViewerModalProps {
  libraryView: LibraryView;
  onClose: () => void;
  onCommand: (c: Command) => number | void;
}

export const LibraryViewerModal: React.FC<LibraryViewerModalProps> = ({
  libraryView,
  onClose,
  onCommand,
}) => {
  const [filter, setFilter] = useState('');
  useEffect(() => () => tableStore.setHovered(null), []);
  const seat = libraryView.seat;

  const filtered = libraryView.cards.filter((entry) => {
    if (!filter.trim()) return true;
    const q = filter.toLowerCase();
    return (
      entry.card.name.toLowerCase().includes(q) ||
      entry.card.type_line.toLowerCase().includes(q)
    );
  });

  const swapTopIndices = (idxA: number, idxB: number) => {
    const k = libraryView.cards.length;
    if (idxA < 0 || idxB < 0 || idxA >= k || idxB >= k) return;
    const order = Array.from({ length: k }, (_, i) => i);
    const tmp = order[idxA];
    order[idxA] = order[idxB];
    order[idxB] = tmp;
    onCommand(cmd.reorderLibraryTop(seat, order));
  };

  return (
    <div className="modal-backdrop">
      <div className="modal-box" style={{ width: 820 }} onClick={(e) => e.stopPropagation()}>
        <div className="modal-header">
          <h2>
            {libraryView.is_full_search
              ? `Search Your Library (${libraryView.total_count} cards)`
              : `Top ${libraryView.cards.length} of Your Library (total ${libraryView.total_count})`}
          </h2>
          <div style={{ display: 'flex', gap: 6 }}>
            <button
              onClick={() => {
                onCommand(cmd.shuffle(seat));
                onClose();
              }}
            >
              Shuffle &amp; Close
            </button>
            <button
              onClick={() => {
                onCommand(cmd.closeLibraryView());
                onClose();
              }}
            >
              Done (No Shuffle)
            </button>
          </div>
        </div>
        <div className="modal-body">
          <div className="form-field">
            <input
              autoFocus
              value={filter}
              onChange={(e) => setFilter(e.target.value)}
              placeholder="Search cards by name or type (e.g. land, creature, Sol Ring)…"
            />
          </div>
          {filtered.length === 0 ? (
            <div className="modal-muted-note" style={{ padding: 16 }}>No matching cards in library view.</div>
          ) : (
            <div className="pile-grid">
              {filtered.map((entry) => (
                <div key={`${entry.index}-${entry.card.name}`} className="pile-card-item">
                  <div style={{ fontSize: 10, color: 'var(--ink-muted)' }}>#{entry.index + 1} from top</div>
                  <CardTile card={entry.card} size="normal" enableSpringTap={false} />
                  <div style={{ fontSize: 11, fontWeight: 600, textAlign: 'center' }}>
                    {entry.card.name}
                  </div>
                  <div className="pile-card-actions">
                    <button onClick={() => onCommand(cmd.moveFromLibrary(seat, entry.index, ['Hand', seat]))}>
                      Hand
                    </button>
                    <button
                      onClick={() =>
                        onCommand(
                          cmd.moveFromLibrary(seat, entry.index, ['Battlefield', { seat, position: null }], false),
                        )
                      }
                    >
                      Field
                    </button>
                    <button
                      onClick={() =>
                        onCommand(
                          cmd.moveFromLibrary(seat, entry.index, ['Battlefield', { seat, position: null }], true),
                        )
                      }
                    >
                      Face-down
                    </button>
                    <button
                      onClick={() => onCommand(cmd.moveFromLibrary(seat, entry.index, ['Graveyard', seat]))}
                    >
                      GY
                    </button>
                    <button onClick={() => onCommand(cmd.moveFromLibrary(seat, entry.index, ['Exile', seat]))}>
                      Exile
                    </button>
                    <button
                      onClick={() => onCommand(cmd.moveFromLibrary(seat, entry.index, ['Library_bottom', seat]))}
                    >
                      Bottom
                    </button>
                    {!libraryView.is_full_search && !filter.trim() && (
                      <>
                        {entry.index > 0 && (
                          <button onClick={() => swapTopIndices(entry.index, entry.index - 1)}>↑</button>
                        )}
                        {entry.index < libraryView.cards.length - 1 && (
                          <button onClick={() => swapTopIndices(entry.index, entry.index + 1)}>↓</button>
                        )}
                      </>
                    )}
                  </div>
                </div>
              ))}
            </div>
          )}
        </div>
      </div>
    </div>
  );
};

interface PlayerDetailsModalProps {
  wishboard?: string[];
  player: PlayerView;
  allPlayers: PlayerView[];
  catalog: ReadonlyMap<number, CardRef>;
  canEdit: boolean;
  onClose: () => void;
  onCommand: (c: Command) => number | void;
}

export const PlayerDetailsModal: React.FC<PlayerDetailsModalProps> = ({
  player,
  allPlayers,
  wishboard,
  catalog,
  canEdit,
  onClose,
  onCommand,
}) => {
  const [alsoAdjustLife, setAlsoAdjustLife] = useState(true);
  const [customCounter, setCustomCounter] = useState('');

  const standardCounters = ['poison', 'energy', 'experience'];
  const allCounterNames = Array.from(
    new Set([...standardCounters, ...Object.keys(player.counters)]),
  );

  // The damage designation follows the physical card through control
  // changes. A stolen commander can even deal damage to its owner.
  const publicCommanders = allPlayers.flatMap((p) =>
    [...p.command, ...p.battlefield, ...p.graveyard, ...p.exile].filter((o) => o.is_commander),
  );
  const damageSources = allPlayers.flatMap((owner) => {
    const names = new Set<string>();
    const self = owner.seat === player.seat;
    if (!self) {
      for (const c of owner.commander_casts) names.add(c.commander_name);
    }
    for (const obj of publicCommanders) {
      if (obj.owner !== owner.seat || (self && obj.controller === owner.seat)) continue;
      const card = resolveCard(obj, catalog);
      if (card) names.add(card.name);
    }
    for (const d of player.commander_damage) {
      if (d.from_seat === owner.seat) names.add(d.commander_name);
    }
    if (!self && names.size === 0) names.add(`${owner.name}'s Commander`);
    return Array.from(names, (commanderName) => ({
      seat: owner.seat, playerName: owner.name, commanderName,
    }));
  });

  return (
    <div className="modal-backdrop" onClick={onClose}>
      <div className="modal-box" style={{ width: 540 }} onClick={(e) => e.stopPropagation()}>
        <div className="modal-header">
          <h2>{player.name} — {player.rules_status ? 'Player Details' : 'Counters & Commander Damage'}</h2>
          <button onClick={onClose}>✕</button>
        </div>
        <div className="modal-body">
          <RulesDetails player={player} wishboard={wishboard} catalog={catalog} />
          <h3 style={{ margin: '0 0 8px', fontSize: 14 }}>Player Counters</h3>
          <div style={{ display: 'flex', flexDirection: 'column', gap: 6, marginBottom: 14 }}>
            {allCounterNames.map((cname) => {
              const val = player.counters[cname] ?? 0;
              return (
                <div key={cname} className="modal-list-row">
                  <span style={{ textTransform: 'capitalize', fontWeight: 600 }}>{cname}</span>
                  <div style={{ display: 'flex', alignItems: 'center', gap: 6 }}>
                    {canEdit && (
                      <button onClick={() => onCommand(cmd.adjustPlayerCounter(player.seat, cname, -1))}>
                        -1
                      </button>
                    )}
                    <strong style={{ minWidth: 24, textAlign: 'center' }}>{val}</strong>
                    {canEdit && (
                      <button onClick={() => onCommand(cmd.adjustPlayerCounter(player.seat, cname, 1))}>
                        +1
                      </button>
                    )}
                  </div>
                </div>
              );
            })}
            {canEdit && (
              <div className="form-row" style={{ marginTop: 4 }}>
                <input
                  style={{
                    flex: 1,
                    background: 'var(--bg-input)',
                    border: '1px solid var(--hairline)',
                    borderRadius: 6,
                    padding: '5px 8px',
                  }}
                  value={customCounter}
                  onChange={(e) => setCustomCounter(e.target.value)}
                  placeholder="Add custom counter (e.g. rad, ticket, monarch)…"
                />
                <button
                  disabled={!customCounter.trim()}
                  onClick={() => {
                    onCommand(cmd.adjustPlayerCounter(player.seat, customCounter.trim(), 1));
                    setCustomCounter('');
                  }}
                >
                  Add +1
                </button>
              </div>
            )}
          </div>

          <h3 style={{ margin: '12px 0 8px', fontSize: 14 }}>Commander Damage Received</h3>
          <label style={{ display: 'flex', alignItems: 'center', gap: 6, marginBottom: 8, fontSize: 12 }}>
            <input
              type="checkbox"
              checked={alsoAdjustLife}
              onChange={(e) => setAlsoAdjustLife(e.target.checked)}
            />
            Also adjust life total when changing commander damage
          </label>
          {damageSources.length === 0 ? (
            <div className="modal-muted-note">No other players at the table yet.</div>
          ) : (
            <div style={{ display: 'flex', flexDirection: 'column', gap: 6 }}>
              {damageSources.map((item) => {
                const entry = player.commander_damage.find(
                  (d) => d.from_seat === item.seat && d.commander_name === item.commanderName,
                );
                const dmg = entry?.damage ?? 0;
                return (
                  <div
                    key={`${item.seat}-${item.commanderName}`}
                    className={`modal-list-row ${dmg >= 21 ? 'is-lethal' : ''}`}
                  >
                    <div>
                      <strong>{item.commanderName}</strong>{' '}
                      <span style={{ color: 'var(--ink-muted)', fontSize: 11 }}>({item.playerName})</span>
                    </div>
                    <div style={{ display: 'flex', alignItems: 'center', gap: 4 }}>
                      {canEdit && (
                        <button
                          onClick={() =>
                            onCommand(
                              cmd.adjustCommanderDamage(
                                player.seat,
                                item.seat,
                                item.commanderName,
                                -1,
                                alsoAdjustLife,
                              ),
                            )
                          }
                        >
                          -1
                        </button>
                      )}
                      <strong
                        style={{
                          minWidth: 32,
                          textAlign: 'center',
                          color: dmg >= 21 ? 'var(--sig-vermilion-ink)' : 'var(--sig-brass-ink)',
                        }}
                      >
                        {dmg}
                      </strong>
                      {canEdit && (
                        <>
                          <button
                            onClick={() =>
                              onCommand(
                                cmd.adjustCommanderDamage(
                                  player.seat,
                                  item.seat,
                                  item.commanderName,
                                  1,
                                  alsoAdjustLife,
                                ),
                              )
                            }
                          >
                            +1
                          </button>
                          <button
                            onClick={() =>
                              onCommand(
                                cmd.adjustCommanderDamage(
                                  player.seat,
                                  item.seat,
                                  item.commanderName,
                                  5,
                                  alsoAdjustLife,
                                ),
                              )
                            }
                          >
                            +5
                          </button>
                        </>
                      )}
                    </div>
                  </div>
                );
              })}
            </div>
          )}
        </div>
        <div className="modal-footer">
          <button onClick={onClose}>Close</button>
        </div>
      </div>
    </div>
  );
};

export const CheatSheetModal: React.FC<{ onClose: () => void }> = ({ onClose }) => (
  <div className="modal-backdrop" onClick={onClose}>
    <div className="modal-box" style={{ width: 480 }} onClick={(e) => e.stopPropagation()}>
      <div className="modal-header">
        <h2>Keyboard Shortcuts &amp; Controls</h2>
        <button onClick={onClose}>✕</button>
      </div>
      <div className="modal-body">
        <table className="kbd-table">
          <tbody>
            <tr><td><kbd>Space</kbd></td><td>Pass priority</td></tr>
            <tr><td><kbd>T</kbd></td><td>Tap / untap hovered or selected permanent(s)</td></tr>
            <tr><td><kbd>D</kbd></td><td>Draw a card</td></tr>
            <tr><td><kbd>U</kbd></td><td>Untap all your permanents</td></tr>
            <tr><td><kbd>Z</kbd> / <kbd>Ctrl+Z</kbd></td><td>Undo last action</td></tr>
            <tr><td><kbd>N</kbd></td><td>Advance to next step</td></tr>
            <tr><td><kbd>E</kbd></td><td>End turn</td></tr>
            <tr><td><kbd>S</kbd></td><td>Shuffle your library</td></tr>
            <tr><td><kbd>H</kbd></td><td>Hold on, I have a response! (Reopen priority)</td></tr>
            <tr><td><kbd>M</kbd></td><td>Toggle Web Audio sound effects</td></tr>
            <tr><td><kbd>Esc</kbd></td><td>Cancel target/attach mode, close focus drawer, clear selection</td></tr>
            <tr><td><kbd>?</kbd></td><td>Toggle this cheat sheet</td></tr>
          </tbody>
        </table>
        <div className="modal-muted-note" style={{ marginTop: 12, lineHeight: 1.48 }}>
          <strong>Mouse &amp; Pointer:</strong> Left-click selects (Shift-click or drag empty felt for multi-select marquee). Double-click taps/untaps on the battlefield or plays/casts from hand. Drag cards smoothly anywhere — drag upward from hand to cast, drag within hand to reorder, or drag multi-selected groups together. Right-click any card, pile, or stack item for full actions.
        </div>
      </div>
      <div className="modal-footer">
        <button className="primary" onClick={onClose}>Got it</button>
      </div>
    </div>
  </div>
);

interface AddBotModalProps {
  seatLabel?: string;
  presets: BotPresetDeck[];
  sparkyDefaultHost: string;
  submitting?: boolean;
  onClose: () => void;
  onAdd: (config: QueuedBotConfig) => void;
}

const PERSONA_OPTIONS: { id: BotPersonaName; label: string; blurb: string }[] = [
  { id: 'Politician', label: 'Politician', blurb: 'Smooth deal-maker; pitches truces & bargains in chat.' },
  { id: 'Archenemy', label: 'Archenemy', blurb: 'Bold table villain; presses combat & calls out leaders.' },
  { id: 'Timmy', label: 'Timmy', blurb: 'Big-mana threat builder; ramps hard & slams haymakers.' },
  { id: 'Control', label: 'Control', blurb: 'Quiet stack watcher; holds up mana & answers key plays.' },
];

export const AddBotModal: React.FC<AddBotModalProps> = ({
  seatLabel,
  presets,
  sparkyDefaultHost,
  submitting = false,
  onClose,
  onAdd,
}) => {
  const [name, setName] = useState('');
  const [persona, setPersona] = useState<BotPersonaName>('Politician');
  const [engine, setEngine] = useState<BotEngineName>('Sparky_llm');
  const [sparkHost, setSparkHost] = useState(sparkyDefaultHost);
  const [sparkHostEdited, setSparkHostEdited] = useState(false);
  const [deckMode, setDeckMode] = useState<'preset' | 'custom'>(presets.length > 0 ? 'preset' : 'custom');
  const [deckModeTouched, setDeckModeTouched] = useState(false);
  const [presetId, setPresetId] = useState(presets[0]?.id ?? '');
  const [customDeckText, setCustomDeckText] = useState('');

  useEffect(() => {
    if (presets.length > 0 && !deckModeTouched && deckMode === 'custom' && !customDeckText.trim()) {
      setDeckMode('preset');
    }
    if (!presetId && presets.length > 0) {
      setPresetId(presets[0].id);
    }
  }, [presets, deckMode, deckModeTouched, customDeckText, presetId]);

  useEffect(() => {
    if (!sparkHostEdited) {
      setSparkHost(sparkyDefaultHost);
    }
  }, [sparkyDefaultHost, sparkHostEdited]);

  const effectivePresetId = presetId || presets[0]?.id || '';
  const selectedPreset = presets.find((p) => p.id === effectivePresetId);

  const canSubmit =
    !submitting &&
    (deckMode === 'preset' ? Boolean(effectivePresetId) : Boolean(customDeckText.trim()));

  const handleSubmit = () => {
    if (!canSubmit) return;
    const deck: BotDeckSource =
      deckMode === 'preset'
        ? ['Preset', { preset_id: effectivePresetId }]
        : ['Custom_decklist', { decklist_text: customDeckText }];
    const deckLabel =
      deckMode === 'preset'
        ? selectedPreset?.name ?? 'Preset Deck'
        : 'Custom Moxfield Deck';
    onAdd({
      name: name.trim() || undefined,
      persona,
      engine,
      deck,
      deckLabel,
      spark_host:
        engine === 'Sparky_llm' && sparkyDefaultHost && sparkHost.trim()
          ? sparkHost.trim()
          : undefined,
    });
  };

  return (
    <div className="modal-backdrop" onClick={onClose}>
      <div className="modal-box" style={{ width: 540 }} onClick={(e) => e.stopPropagation()}>
        <div className="modal-header">
          <h2>Add AI Bot{seatLabel ? ` — ${seatLabel}` : ''}</h2>
          <button onClick={onClose}>✕</button>
        </div>
        <div className="modal-body">
          <div className="form-field">
            <label>Bot Persona</label>
            <div className="bot-choice-grid">
              {PERSONA_OPTIONS.map((opt) => (
                <button
                  type="button"
                  key={opt.id}
                  className={`bot-choice-card ${persona === opt.id ? 'selected' : ''}`}
                  onClick={() => setPersona(opt.id)}
                >
                  <strong>{opt.label}</strong>
                  <span>{opt.blurb}</span>
                </button>
              ))}
            </div>
          </div>

          <div className="form-field">
            <label>Decision Engine</label>
            <div className="bot-choice-grid two-col">
              <button
                type="button"
                className={`bot-choice-card ${engine === 'Sparky_llm' ? 'selected' : ''}`}
                onClick={() => setEngine('Sparky_llm')}
              >
                <strong>TensorFold LLM (NemoChonk-Nano-95B-A7B-Preview)</strong>
                <span>Uses the configured TensorFold / OpenAI-compatible server + Social Ledger chat; auto-falls back to fast Heuristic if unreachable.</span>
              </button>
              <button
                type="button"
                className={`bot-choice-card ${engine === 'Heuristic' ? 'selected' : ''}`}
                onClick={() => setEngine('Heuristic')}
              >
                <strong>Fast Heuristic</strong>
                <span>Instant deterministic Fourtop Commander pilot with persona table talk.</span>
              </button>
            </div>
          </div>

          {engine === 'Sparky_llm' && (
            <div className="form-field">
              <label>TensorFold / Model Server Host</label>
              {sparkyDefaultHost ? (
                <input
                  value={sparkHost}
                  onChange={(e) => {
                    setSparkHostEdited(true);
                    setSparkHost(e.target.value);
                  }}
                  placeholder={sparkyDefaultHost}
                />
              ) : (
                <div className="modal-muted-note" style={{ padding: '6px 2px' }}>
                  Server default (TensorFold) — using server&apos;s configured model endpoint
                </div>
              )}
            </div>
          )}

          <div className="form-field">
            <label>Deck</label>
            <div className="preset-row" style={{ marginBottom: 8 }}>
              <button
                type="button"
                className={deckMode === 'preset' ? 'primary' : ''}
                disabled={presets.length === 0}
                onClick={() => {
                  setDeckModeTouched(true);
                  setDeckMode('preset');
                }}
              >
                Playgroup &amp; Preset Decks ({presets.length})
              </button>
              <button
                type="button"
                className={deckMode === 'custom' ? 'primary' : ''}
                onClick={() => {
                  setDeckModeTouched(true);
                  setDeckMode('custom');
                }}
              >
                Paste Moxfield / Decklist
              </button>
            </div>

            {deckMode === 'preset' ? (
              <select
                value={effectivePresetId}
                onChange={(e) => setPresetId(e.target.value)}
              >
                {presets.map((p) => (
                  <option key={p.id} value={p.id}>
                    {p.name} — {p.commander} ({p.source_label})
                  </option>
                ))}
              </select>
            ) : (
              <textarea
                rows={7}
                value={customDeckText}
                onChange={(e) => setCustomDeckText(e.target.value)}
                placeholder={'Commander:\n1 Aesi, Tyrant of Gyre Strait\n\nDeck:\n1 Sol Ring\n1 Command Tower\n12 Forest\n10 Island'}
              />
            )}
          </div>

          <div className="form-field" style={{ marginBottom: 0 }}>
            <label>Seat Name (optional)</label>
            <input
              value={name}
              onChange={(e) => setName(e.target.value)}
              placeholder={
                selectedPreset && deckMode === 'preset'
                  ? `Auto: ${selectedPreset.commander.split(',')[0]} (${persona})`
                  : `Auto: Bot (${persona})`
              }
            />
          </div>
        </div>
        <div className="modal-footer">
          <button onClick={onClose}>Cancel</button>
          <button className="primary" disabled={!canSubmit} onClick={handleSubmit}>
            {submitting ? 'Seating Bot…' : 'Seat Bot'}
          </button>
        </div>
      </div>
    </div>
  );
};
