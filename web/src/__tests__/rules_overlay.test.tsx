import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { after, afterEach, beforeEach, describe, it } from 'node:test';
import { JSDOM } from 'jsdom';
import { act, type ReactNode } from 'react';
import { createRoot, type Root } from 'react-dom/client';
import { transformWithEsbuild } from 'vite';
import { computeAutoLaneMoves, computeAutoStackGroups } from '../engine/autoLanes';
import { INITIAL_COMPILE_JOB_STATE } from '../components/CardCoverageWidget';
import type { RulesLobbyPanelProps } from '../components/RulesOverlay';
import { needsTargetOrChoiceConfirmation, rulesPlayLabels, type BotEngine, type RulesAction, type RulesLegalChoice, type RulesPrompt } from '../protocol';
import { OCAML_RULES_PROMPT_FIXTURES, OCAML_SERVER_MSG_FIXTURES } from './ocaml_wire_fixtures.generated';

// Flatten nested CSS for jsdom so layer assertions use the actual table stylesheet.
const { code: css } = await transformWithEsbuild(
  readFileSync(new URL('../styles.css', import.meta.url), 'utf8'),
  'styles.css',
  { loader: 'css', target: 'chrome100' },
);
const { window } = new JSDOM(`<!doctype html><style>${css}</style><div id="root"></div>`, {
  url: 'http://localhost/',
});
const { document } = window;
Object.assign(globalThis, {
  window, document, IS_REACT_ACT_ENVIRONMENT: true,
  ResizeObserver: class { observe() {} disconnect() {} },
});
Object.defineProperty(globalThis, 'localStorage', { value: window.localStorage, configurable: true });
// The table store and sound preferences read localStorage on first import.
const { CardTile } = await import('../components/CardTile');
const { RulesLobbyPanel, RulesPromptOverlay, TargetPickerOverlay, resolveRulesTargetDisplay } = await import('../components/RulesOverlay');

let root: Root;
beforeEach(() => { root = createRoot(document.getElementById('root')!); });
afterEach(() => { act(() => root.unmount()); });
after(() => window.close());

function render(node: ReactNode) {
  act(() => root.render(node));
}

function button(selector: string) {
  const el = document.querySelector<HTMLButtonElement>(selector);
  assert.ok(el, `Missing button ${selector}`);
  return el;
}

const rules = OCAML_SERVER_MSG_FIXTURES.find((msg) => msg[0] === 'Rules_state')![1];
const view = OCAML_SERVER_MSG_FIXTURES.find((msg) => msg[0] === 'View')![1].view;
const presets = OCAML_SERVER_MSG_FIXTURES.find((msg) => msg[0] === 'Bots')![1].presets;

describe('prepared battlefield spells', () => {
  it('shows the inset spell between priority windows and keeps cast separate from activations', () => {
    const obj = view.players[0].battlefield.find((o) => o.prepared_spell);
    assert.ok(obj);
    assert.equal(obj.card?.name, 'Emeritus of Conflict');
    assert.equal(obj.prepared_spell, 'Lightning Bolt');
    assert.equal(obj.card.faces[1].name, obj.prepared_spell);
    assert.equal(view.players[0].command[0].prepared_spell, null);
    const choice = (card_name: string, index: number): RulesLegalChoice => ({
      index,
      kind: ['Cast_spell', {
        card_id: obj.id, card_name, from_command_zone: false, effective_mana_value: 1, target: null,
      }],
      description: card_name,
    });
    const spell = choice('Lightning Bolt', 1);
    const ability = choice('Activate ability', 2);
    assert.equal(rulesPlayLabels([], [obj]).has(obj.id), false);
    assert.equal(rulesPlayLabels([ability], [obj]).get(obj.id), 'ACT');
    assert.equal(rulesPlayLabels([spell, ability], [obj]).get(obj.id), 'CAST');
    assert.equal(rulesPlayLabels([choice('Lightning Bolt [Kicked]', 3)], [obj]).get(obj.id), 'CAST');
    assert.equal(rulesPlayLabels([ability, spell], [obj]).get(obj.id), 'CAST');
    render(<CardTile obj={obj} enableSpringTap={false} />);
    assert.equal(document.querySelector('.card-badge.prepared')?.textContent, 'PREPARED');
    assert.match(document.querySelector('.card-tile')!.getAttribute('title')!, /Lightning Bolt/);
    assert.equal(document.querySelector('.card-cast-tab'), null);
    render(<CardTile obj={obj} castableHint enableSpringTap={false} />);
    assert.equal(document.querySelector('.card-cast-tab')?.textContent, 'CAST');
    render(<CardTile obj={{ ...obj, prepared_spell: null }} enableSpringTap={false} />);
    assert.equal(document.querySelector('.card-badge.prepared'), null);
  });
});

describe('generated token identities', () => {
  const base = view.players[0].battlefield.find((obj) => obj.prepared_spell)!;
  const token = (keyword: string) => ({
    ...base.card!, layout: 'token', name: 'Phyrexian Wurm Token', is_token: true,
    is_land: false, type_line: 'Token Artifact Creature — Phyrexian Wurm',
    power: '3', toughness: '3', oracle_text: keyword + '\nColorless', faces: [],
  });
  const touch = token('Deathtouch');
  const life = token('Lifelink');
  const catalog = new Map([[9, touch], [10, life]]);
  const wurm = (id: number, card_id: number) => ({
    ...base, id, card: null, card_id, tapped: false, is_commander: false, rules_status: null,
    note: '', prepared_spell: null, counters: {}, attached_to: null, stack_count: 1,
  });
  const objects = [wurm(51, 9), wurm(52, 10), { ...wurm(53, 9), card: touch }, wurm(54, 10)];

  it('stacks matching inline and catalog faces and keeps each group together when tidying', () => {
    const board = [
      { ...wurm(50, 10), counters: { '+1/+1': 1 } }, ...objects,
      { ...wurm(55, 9), card: { ...touch, power: '4' } },
      { ...wurm(56, 10), face_down: true }, { ...wurm(57, 9), tapped: true },
    ];
    const groups = computeAutoStackGroups(board, catalog, 0, true, new Set());
    assert.deepEqual([...groups.hiddenByStack], [[53, 51], [54, 52]]);
    const positions = new Map(computeAutoLaneMoves(board, catalog, groups.hiddenByStack));
    assert.deepEqual(positions.get(53), positions.get(51));
    assert.deepEqual(positions.get(54), positions.get(52));
    assert.notDeepEqual(positions.get(51), positions.get(52));
    assert.notDeepEqual(positions.get(50), positions.get(52));
    const expanded = new Set([groups.stackSizeForRep.get(51)!.key]);
    const reset = objects.map((o) => ({ ...o, card_id: o.card_id + 20 }));
    const again = computeAutoStackGroups(reset, new Map([[29, touch], [30, life]]), 0, true, expanded);
    assert.deepEqual([...again.hiddenByStack], [[54, 52]]);
    const land = { ...touch, name: 'Wastes', type_line: 'Basic Land', is_land: true, is_token: false };
    const lands = computeAutoStackGroups(objects.slice(0, 2), new Map([[9, land], [10, land]]), 0, true, new Set());
    assert.deepEqual(lands.stackSizeForRep.get(51), { count: 2, key: '0:Wastes' });
  });

  it('confirms a voluntary mana sacrifice and leaves ordinary one-click casts alone', () => {
    const name = 'Eldrazi Spawn Token';
    const choice = (card_name: string): RulesLegalChoice => ({
      index: 4, kind: ['Cast_spell', { card_id: 51, card_name, target: null,
        effective_mana_value: 0, from_command_zone: false }], description: card_name,
    });
    const ability = choice(`Activate: ${name} — Sacrifice: Add {C}`);
    assert.equal(needsTargetOrChoiceConfirmation([ability]), true);
    assert.equal(needsTargetOrChoiceConfirmation([choice('Sol Ring')]), false);
    assert.equal(rulesPlayLabels([ability], objects).get(51), 'ACT');
    let selected: number | null = null;
    let confirmed = false;
    const show = () => render(<TargetPickerOverlay view={view} catalog={catalog} compact
      mySeat={0} cardName={name} choices={[ability]} selectedIndex={selected}
      onSelectIndex={i => { selected = i; }} onCancel={() => { selected = null; }}
      onConfirm={() => { confirmed = true; }} />);
    show();
    assert.equal(button('.target-confirm-btn').disabled, true);
    act(() => button('.target-picker-grid button').click());
    assert.equal(selected, 4);
    show();
    assert.match(button('.target-confirm-btn').textContent!, /Confirm Activation/);
    act(() => button('[data-target-cancel]').click());
    assert.equal(confirmed, false);
    assert.equal(selected, null);
    act(() => button('.target-picker-grid button').click());
    show();
    act(() => button('.target-confirm-btn').click());
    assert.equal(confirmed, true);
  });

  it('distinguishes the Wurms in combat, target and sacrifice choices without changing the action', () => {
    const board = { ...view, players: [{ ...view.players[0], battlefield: objects }, view.players[1]] };
    const actions: RulesAction[] = [];
    const show = (prompt: RulesPrompt) => render(
      <RulesPromptOverlay prompt={prompt} view={board} catalog={catalog} mySeat={0} formFactor="compact-portrait"
        onRulesAction={(a) => actions.push(a)} />,
    );
    const target = resolveRulesTargetDisplay(['Permanent', 51], '', board, catalog, 0);
    assert.match(target.sub, /3\/3 · Deathtouch/);
    show(['Declare_attackers', { eligible_attackers: [51, 52], legal_defenders: [1] }]);
    assert.match(document.body.textContent!, /3\/3 · Deathtouch/);
    assert.match(document.body.textContent!, /3\/3 · Lifelink/);
    show(['Declare_blockers', { incoming_attackers: [51], eligible_blockers: [52] }]);
    assert.match(document.querySelector('.combat-block-bar')!.textContent!, /3\/3 · Deathtouch/);
    assert.match(document.querySelector('.combat-block-bar')!.textContent!, /3\/3 · Lifelink/);
    show(['Choose_options', {
      header: 'Sacrifice a creature', min_choices: 1, max_choices: 1,
      options: [touch.name + ' (#51)', life.name + ' (#52)', 'Hidden (#53)'],
    }]);
    assert.deepEqual(Array.from(document.querySelectorAll('.rules-option-text'), el => el.textContent), [
      'Phyrexian Wurm Token (#51) — 3/3 · Deathtouch',
      'Phyrexian Wurm Token (#52) — 3/3 · Lifelink',
      'Hidden (#53)',
    ]);
    act(() => button('.rules-option-btn:nth-child(2)').click());
    act(() => button('.rules-choice-modal .modal-footer button').click());
    assert.deepEqual(actions, [['Choose_option_indices', { indices: [1] }]]);
  });
});

function lobby(seated: number, props: Partial<RulesLobbyPanelProps> = {}) {
  const seats = Array.from({ length: seated }, (_, seat) => ({
    ...rules.seats_readiness[0], seat, name: `Player ${seat + 1}`, coverage: null,
  }));
  render(
    <RulesLobbyPanel
      rulesState={{
        ...rules, phase: ['Lobby'], seats_readiness: seats, can_start: seated >= 2,
        start_blocker: seated < 2 ? 'Need at least 2 seated players' : null,
      }}
      maxSeats={4} mySeat={0} presets={presets} canManageBots addingBot={false} starting={false}
      compileState={INITIAL_COMPILE_JOB_STATE}
      onLoadPresetDeck={() => {}} onOpenDeckImport={() => {}} onAddBotSeat={() => {}}
      onFillBotsAndStart={() => {}} onStartRulesGame={() => {}} onSwitchToManual={() => {}}
      onCompileMissing={() => {}}
      {...props}
    />,
  );
}

describe('rules lobby launch', () => {
  it('starts solo with one click, using the chosen engine without manual bot setup', () => {
    const fills: BotEngine[] = [];
    const customized: number[] = [];
    lobby(1, {
      onFillBotsAndStart: (engine) => fills.push(engine),
      onAddBotSeat: (seat) => customized.push(seat),
    });
    const fill = button('.rules-lobby-footer button.primary.rules-quickstart-btn');
    assert.equal(window.getComputedStyle(fill.closest('.rules-lobby-footer')!).position, 'sticky');
    assert.ok(parseFloat(window.getComputedStyle(fill).minHeight) >= 60);
    assert.match(fill.textContent, /Fill Bots & Start/);
    assert.match(fill.textContent, /3 open seats.*random bot decks and personalities.*immediately/);
    assert.equal(fill.disabled, false);
    assert.equal(document.querySelector('.rules-start-blocker, .rules-seat-open-act.primary'), null);
    act(() => fill.click());
    act(() => button('.rules-fill-bot-group button:last-child').click());
    act(() => fill.click());
    assert.deepEqual(fills, [['Heuristic'], ['Sparky_llm']]);
    assert.deepEqual(customized, []);
    act(() => button('.rules-seat-open-act').click());
    assert.deepEqual(customized, [2]);
  });

  it('promotes starting with seated players only when the table is full', () => {
    let starts = 0;
    const onStartRulesGame = () => { starts++; };
    lobby(3, { onStartRulesGame });
    assert.match(button('.rules-quickstart-btn.primary').textContent, /1 open seat /);
    act(() => button('.rules-start-btn:not(.primary)').click());
    lobby(4, { onStartRulesGame });
    assert.equal(document.querySelector('.rules-quickstart-btn, .rules-fill-bot-group'), null);
    act(() => button('.rules-start-btn.primary').click());
    assert.equal(starts, 2);
  });

  it('keeps an unsupported deck loaded and distinguishes missing rules from partial support', () => {
    const host = rules.seats_readiness[0];
    const coverage = {
      ...host.coverage!, rules_fallback: 1, missing_rules_cards: ['Abrade'],
      rules_partial: 1, partial_rules_cards: [['Custom spell', 'Missing optional payment'] as [string, string]],
    };
    const seat = { ...host, coverage, deck_valid: false, deck_error: 'Unsupported rules cards (1): Abrade' };
    lobby(1, { rulesState: { ...rules, phase: ['Lobby'], seats_readiness: [seat], can_start: false } });
    assert.match(document.querySelector('.rules-deck-ready-note')!.textContent, /Prosper, Tome-Bound/);
    assert.match(document.querySelector('.rules-start-blocker')!.textContent, /1 unsupported card/);
    assert.match(document.querySelector('.rules-seat-error')!.textContent, /Abrade/);
    assert.match(document.querySelector('.rules-seat-tile details')!.textContent, /Missing optional payment/);
    assert.ok(button('.rules-quickstart-btn').disabled);
  });

  it('shows Request Engine Upgrade in the lobby for a partial-only deck when webhook is configured', () => {
    const host = rules.seats_readiness[0];
    let requestedSeat: number | null | undefined = undefined;
    const coverage = {
      ...host.coverage!,
      missing_catalog_cards: [],
      rules_fallback: 0,
      missing_rules_cards: [],
      rules_partial: 1,
      partial_rules_cards: [['Court of Grace', 'Monarch not modeled'] as [string, string]],
      upgrade_webhook_configured: true,
      upgrade_requested_cards: [],
    };
    const seat = { ...host, coverage, deck_valid: true, deck_error: null };
    lobby(1, {
      rulesState: { ...rules, phase: ['Lobby'], seats_readiness: [seat], can_start: false },
      onRequestEngineUpgrade: ({ targetSeat }) => { requestedSeat = targetSeat ?? null; },
    });
    const upgradeBtn = Array.from(document.querySelectorAll('button')).find((b) =>
      b.textContent?.includes('Request Engine Upgrade (1)'),
    );
    assert.ok(upgradeBtn, 'expected Request Engine Upgrade button for partial-only deck');
    act(() => upgradeBtn.click());
    assert.equal(requestedSeat, null);
    // Disables upgrade button while a deck import/preset load is in flight or any upgrade request is active
    lobby(1, {
      rulesState: { ...rules, phase: ['Lobby'], seats_readiness: [seat], can_start: false },
      deckImporting: true,
      onRequestEngineUpgrade: () => {},
    });
    const importingBtn = Array.from(document.querySelectorAll('button')).find((b) =>
      b.textContent?.includes('Request Engine Upgrade'),
    );
    assert.ok(importingBtn?.disabled, 'expected upgrade button disabled while deckImporting');
    lobby(1, {
      rulesState: { ...rules, phase: ['Lobby'], seats_readiness: [seat], can_start: false },
      upgradeRequestingTarget: 1,
      onRequestEngineUpgrade: () => {},
    });
    const busyBtn = Array.from(document.querySelectorAll('button')).find((b) =>
      b.textContent?.includes('Requesting'),
    );
    assert.ok(busyBtn?.disabled, 'expected upgrade button disabled while another seat upgrade is in flight');
  });

  it('keeps the launch guards for missing decks, compilation and spectators', () => {
    lobby(1, { rulesState: { ...rules, seats_readiness: [{ ...rules.seats_readiness[0], deck_valid: false }] } });
    assert.ok(button('.rules-quickstart-btn').disabled);
    lobby(1, { compileState: { ...INITIAL_COMPILE_JOB_STATE, active: true } });
    assert.ok(button('.rules-quickstart-btn').disabled);
    lobby(1, { mySeat: null, canManageBots: false });
    assert.ok(button('.rules-quickstart-btn').disabled);
    lobby(0, { mySeat: null });
    assert.equal(button('.rules-quickstart-btn').disabled, false);
  });

  it('prevents a second launch or engine change while the server prepares decks', () => {
    lobby(2, { starting: true });
    assert.match(document.querySelector('.rules-start-blocker')!.textContent, /Starting the game/);
    for (const selector of ['.rules-quickstart-btn', '.rules-start-btn', '.rules-fill-bot-group button', '.rules-seat-open-act']) {
      assert.ok(button(selector).disabled);
    }
  });
});

function layer(selector: string) {
  const element = document.querySelector(selector);
  assert.ok(element, `Missing layer ${selector}`);
  return Number(window.getComputedStyle(element).zIndex);
}

describe('rules prompt layers', () => {
  const promptProps = { view, catalog: new Map(), mySeat: 0, formFactor: 'compact-portrait' } as const;
  const board = (
    <>
      <div className="arena-mid-ribbon"><div className="stack-strip" /></div>
      <div className="compact-hud-bar" /><div className="compact-right-rail" />
      <div className="compact-hand-slot" /><div className="compact-stack-sheet" />
      <div className="side-panel" /><div className="ctx-menu" /><div className="card-zoom" />
    </>
  );

  it('portals the decision above the board and preserves the submitted card order', () => {
    const actions: RulesAction[] = [];
    const prompt: RulesPrompt = ['Choose_options', {
      header: 'Order the top three cards, top first', min_choices: 3, max_choices: 3, options: ['A', 'B', 'C'],
    }];
    render(
      <div className="ff-compact-portrait">
        <div className="table-main is-table-active">
          {board}
          <div className="self-area-wrap">
            <RulesPromptOverlay {...promptProps} prompt={prompt} onRulesAction={(a) => actions.push(a)} />
          </div>
        </div>
      </div>,
    );
    assert.ok(document.querySelector('body > .modal-backdrop > .rules-choice-modal[aria-modal="true"]'));
    const modal = layer('.modal-backdrop');
    for (const selector of ['.arena-mid-ribbon', '.compact-hud-bar', '.compact-right-rail',
      '.compact-hand-slot', '.compact-stack-sheet', '.side-panel', '.ctx-menu']) {
      assert.ok(modal > layer(selector), `Decision must cover ${selector}`);
    }
    const confirm = button('.rules-choice-modal .modal-footer button');
    assert.ok(confirm.disabled);
    for (const n of [3, 1, 2]) act(() => button(`.rules-option-btn:nth-child(${n})`).click());
    act(() => confirm.click());
    assert.deepEqual(actions, [['Choose_option_indices', { indices: [2, 0, 1] }]]);
  });

  it('supports no casualty payment, a single sacrifice, and two independent cascade decisions', () => {
    const actions: RulesAction[] = [];
    const show = (viewVersion: number, header: string, min_choices: number, options: string[]) =>
      render(<RulesPromptOverlay {...promptProps} viewVersion={viewVersion}
        prompt={['Choose_options', { header, min_choices, max_choices: 1, options }]}
        onRulesAction={a => actions.push(a)} />);
    const confirm = () => button('.rules-choice-modal .modal-footer button');
    const pick = (index: number) => act(() => button(`.rules-option-btn:nth-child(${index + 1})`).click());
    const casualty = (version: number) =>
      show(version, 'Casualty 1 — sacrifice a creature to copy Raise the Alarm, or choose none', 0,
        ['Silverquill, the Disputant (#51)', 'Soldier Token (#54)']);
    casualty(1);
    assert.equal(confirm().disabled, false);
    act(() => confirm().click());
    casualty(2);
    pick(0);
    pick(1);
    act(() => confirm().click());

    const cascade = (version: number) =>
      show(version, 'Cast without paying its mana cost?', 1, ['Decline', 'Cast Sol Ring (#88)']);
    cascade(3);
    assert.equal(confirm().disabled, true);
    pick(1);
    act(() => confirm().click());
    cascade(4);
    assert.equal(confirm().disabled, true);
    pick(0);
    act(() => confirm().click());
    assert.deepEqual(actions, [[], [1], [1], [0]].map(indices => ['Choose_option_indices', { indices }]));
  });

  it('retains the compact opening hand layout and lets cards preview over it', () => {
    const opening = OCAML_RULES_PROMPT_FIXTURES.find((p) => p[0] === 'Opening_hand')!;
    render(<><div className="self-area-wrap">
      <RulesPromptOverlay {...promptProps} prompt={opening} onRulesAction={() => {}} />
    </div><div className="card-zoom" /></>);
    const sheet = document.querySelector('body > .opening-hand-backdrop > .opening-hand-sheet');
    assert.ok(sheet);
    assert.equal(window.getComputedStyle(sheet).maxHeight, '100dvh');
    assert.ok(layer('.card-zoom') > layer('.opening-hand-backdrop'));
  });

  it('describes a new mulligan round after bottoming, including a last mulligan to zero', () => {
    const actions: RulesAction[] = [];
    const show = (ids: number[]) => render(
      <RulesPromptOverlay {...promptProps} onRulesAction={(a) => actions.push(a)}
        prompt={['Opening_hand', {
          stage: ['Decide'], hand_card_ids: ids, mulligans_taken: 7 - ids.length,
          next_mulligan_free: false, can_mulligan: ids.length > 0, bottom_count: 0,
        }]} />
    );
    show([11]);
    assert.doesNotMatch(document.querySelector('.opening-hand-badge')!.textContent, /free/i);
    assert.match(button('.opening-btn-keep').textContent, /^Keep 1/);
    assert.match(button('.opening-btn-mull').textContent, /^Mulligan to 0/);
    act(() => button('.opening-btn-mull').click());
    const bottom = OCAML_RULES_PROMPT_FIXTURES.find((p) => p[0] === 'Opening_hand' && p[1].stage[0] === 'Bottom')!;
    render(<RulesPromptOverlay {...promptProps} prompt={bottom} onRulesAction={() => {}} />);
    assert.doesNotMatch(button('.opening-btn-keep').textContent, /keep/i);
    assert.ok(button('.opening-btn-keep').disabled);
    show([]);
    assert.equal(document.querySelector('.opening-btn-mull'), null);
    assert.match(button('.opening-btn-keep').textContent, /^Keep 0/);
    act(() => button('.opening-btn-keep').click());
    assert.deepEqual(actions, [
      ['Choose_option_indices', { indices: [1] }], ['Choose_option_indices', { indices: [0] }],
    ]);
  });

  it('names the pending opening declaration without listing players who already declared', () => {
    const [self, other] = view.players;
    const mulliganStatus = [
      { seat: self.seat, mulligans_taken: 1, kept: false },
      { seat: other.seat, mulligans_taken: 0, kept: false },
    ];
    render(<RulesPromptOverlay {...promptProps} view={{ ...view, priority: other.seat }}
      mySeat={self.seat} prompt={null} mulliganStatus={mulliganStatus} onRulesAction={() => {}} />);
    assert.equal(document.querySelector('.opening-waiting-pill')!.textContent,
      `Opening hands · Waiting for ${other.name}…`);
  });

  it('places target and combat actions above the compact stack sheet and hand', () => {
    render(
      <div className="ff-compact-portrait">
        <div className="table-main is-table-active">
          {board}
          <TargetPickerOverlay {...promptProps} compact cardName="Spell" choices={[]} selectedIndex={null}
            onSelectIndex={() => {}} onConfirm={() => {}} onCancel={() => {}} />
          {OCAML_RULES_PROMPT_FIXTURES.filter((p) => p[0] === 'Declare_attackers' || p[0] === 'Declare_blockers')
            .map((p) => <RulesPromptOverlay key={p[0]} {...promptProps} prompt={p} onRulesAction={() => {}} />)}
        </div>
      </div>,
    );
    for (const bar of ['.target-picker-bar', '.combat-attack-bar', '.combat-block-bar']) {
      assert.ok(layer(bar) > Math.max(layer('.compact-stack-sheet'), layer('.compact-hand-slot')));
    }
  });
});

const { PlayerArea } = await import('../components/PlayerArea');
const { PlayerDetailsModal, PileViewerModal } = await import('../components/Modals');

const { RulesStatusChip } = await import('../components/RulesStatus');

describe('Attractions and alternative plays', () => {
  const player = view.players[0];
  const catalog = new Map();
  const attraction = player.battlefield.find((obj) => obj.rules_status?.attraction_lights.length)!;
  const priority = OCAML_RULES_PROMPT_FIXTURES.find((p) => p[0] === 'Priority')![1];
  const specials = priority.choices.filter((c) => c.kind[0] === 'Special_action');

  it('uses printed lights, shows each midway card and keeps public counts separate from owner names', () => {
    assert.deepEqual(attraction.rules_status?.attraction_lights, [2, 6]);
    render(<CardTile obj={attraction} enableSpringTap={false} />);
    assert.deepEqual([...document.querySelectorAll('.attraction-lights b')].map((el) => el.textContent), ['2', '6']);
    assert.match(document.querySelector<HTMLElement>('.card-tile')!.title, /Midway — Ancestral Vision/);
    const opened: number[] = [];
    for (const compact of [true, false]) {
      render(<RulesStatusChip player={player} compact={compact} onOpen={(s) => opened.push(s)} />);
      const chip = button('.rules-status-chip');
      assert.match(chip.title, /Attraction deck 20 · Junkyard 1/);
      assert.match(chip.title, /Last Visit 6 — Balloon Stand/);
      act(() => chip.click());
    }
    assert.deepEqual(opened, [player.seat, player.seat]);
    const props = { player, catalog, allPlayers: view.players, onCommand: () => {}, onClose: () => {}, canEdit: false };
    render(<PlayerDetailsModal {...props} />);
    const panel = () => document.querySelector('.player-rules-details')!.textContent!;
    assert.match(panel(), /Rolled 1, 6 · Balloon Stand/);
    assert.match(panel(), /Information Booth/);
    assert.match(panel(), /Tickets · 2/);
    assert.match(panel(), /Wishboard · 2/);
    assert.doesNotMatch(panel(), /Cunning Wish/);
    render(<PlayerDetailsModal {...props} wishboard={rules.players_meta[0].wishboard} />);
    assert.match(panel(), /Cunning Wish/);
  });

  it('labels suspend and foretell separately and confirms each original wire index', () => {
    const labels = rulesPlayLabels(specials, []);
    assert.deepEqual([...labels], [[16, 'SUSPEND'], [17, 'FORETELL']]);
    for (const choice of specials) {
      assert.ok(choice.kind[0] === 'Special_action');
      const { card_name: cardName, action, cost } = choice.kind[1];
      const selected: number[] = [];
      let confirmed = false;
      const props = {
        choices: [choice], cardName, catalog, view, compact: false, mySeat: 0,
        onSelectIndex: (index: number) => selected.push(index),
        onConfirm: () => { confirmed = true; }, onCancel: () => {},
      };
      render(<TargetPickerOverlay {...props} selectedIndex={null} />);
      assert.equal(button('.target-confirm-btn').disabled, true);
      const option = button('.target-choice-btn');
      assert.ok(option.textContent?.includes(cost));
      assert.ok(option.textContent?.includes(action[0] === 'Suspend' ? '4 time counters' : 'face down'));
      act(() => option.click());
      assert.deepEqual(selected, [choice.index]);
      render(<TargetPickerOverlay {...props} selectedIndex={selected[0]} />);
      assert.equal(button('.target-confirm-btn').textContent, `✓ Confirm ${action[0]}`);
      act(() => button('.target-confirm-btn').click());
      assert.ok(confirmed);
    }
  });

  it('can choose a normal cast alongside Foretell and shows the face-down status without an identity', () => {
    const foretell = specials[1];
    const cast: RulesLegalChoice = {
      index: 8, description: 'Cast Delayed Blast Fireball',
      kind: ['Cast_spell', { card_id: 17, card_name: 'Delayed Blast Fireball', from_command_zone: false,
        effective_mana_value: 3, target: null }],
    };
    for (const choices of [[cast, foretell], [foretell, cast]]) {
      assert.equal(rulesPlayLabels(choices, []).get(17), 'CAST');
      render(<TargetPickerOverlay choices={choices} cardName="Delayed Blast Fireball" catalog={catalog}
        view={view} compact mySeat={0} onSelectIndex={() => {}} onConfirm={() => {}} onCancel={() => {}}
        selectedIndex={cast.index} />);
      assert.equal(button('.target-confirm-btn').textContent, '✓ Confirm Cast');
      assert.equal(document.querySelectorAll('.target-choice-btn').length, 2);
    }
    const status = { ...attraction.rules_status!, midway: [], attraction_lights: [], foretold: true };
    render(<CardTile obj={{ ...attraction, face_down: true, card: null, card_id: null, rules_status: status }}
      enableSpringTap={false} />);
    const hidden = document.querySelector<HTMLElement>('.card-tile')!;
    assert.equal(hidden.title, 'Face-down card · Foretold');
    assert.doesNotMatch(hidden.outerHTML, /Balloon Stand|Delayed Blast/);
    render(<CardTile obj={{ ...attraction, rules_status: { ...status, foretold: false, suspended: 3 },
      counters: { time: 3 } }} enableSpringTap={false} />);
    assert.equal(document.querySelector('.rules-badge')?.textContent, 'Suspended · 3 time');
    assert.equal(document.querySelector('.counter'), null);
  });
});


describe('two commanders', () => {
  const catalog = new Map();
  const [self, other] = view.players;
  const template = self.battlefield[0];
  const partners = ['Jenny Flint', 'Madame Vastra'].map((name, i) => ({
    ...template, id: 300 + i, owner: self.seat, controller: self.seat, is_commander: true,
    card_id: null, card: { ...template.card!, name }, zone: ['Command', self.seat] as ['Command', number],
  }));
  const player = {
    ...self, command: partners, battlefield: [], hand: [], graveyard: [], exile: [],
    commander_casts: partners.map((o, i) => ({ commander_name: o.card.name, count: i + 1 })),
    emblems: ['Tamiyo, Seasoned Scholar — No maximum hand size'],
  };
  const opponent = { ...other, command: [], commander_casts: [], battlefield: [] };
  const playableCardIds = new Set(partners.map((o) => o.id));

  it('renders both leaders at mulligan time, including compact names', () => {
    const opening = OCAML_RULES_PROMPT_FIXTURES.find((p) => p[0] === 'Opening_hand')!;
    render(<RulesPromptOverlay view={{ ...view, players: [player, opponent] }} catalog={catalog}
      mySeat={player.seat} prompt={opening} onRulesAction={() => {}} formFactor="compact-portrait" />);
    const tiles = Array.from(document.querySelectorAll<HTMLElement>('.opening-cmdr-tile'));
    assert.deepEqual(tiles.map((tile) => tile.title), ['Jenny Flint', 'Madame Vastra']);
    assert.equal(document.querySelector('.opening-cmdr-names')?.textContent, 'Jenny Flint & Madame Vastra');
  });

  it('shows each tax and sends the clicked physical card, with a picker for compact piles', () => {
    const clicks: number[] = [];
    const piles: string[] = [];
    const props = {
      player, allPlayers: [player, opponent], catalog, mySeat: player.seat,
      isSelf: true, hasPriority: true, isActiveTurn: true, isRulesActive: true, playableCardIds,
      pendingPickMode: 'none' as const, onCommand: () => 0, onOpenContextMenu: () => {},
      onOpenPlayerDetails: () => {}, onPickTargetObject: () => {}, onPickTargetPlayer: () => {},
      onRulesCardClick: (obj: {id: number}) => clicks.push(obj.id),
      onOpenPile: (_seat: number, pile: string) => piles.push(pile),
    };
    render(<PlayerArea {...props} />);
    const cast = document.querySelectorAll<HTMLElement>('.cmd-pile .is-castable');
    assert.equal(cast.length, 2);
    act(() => cast[1].click());
    act(() => cast[0].click());
    assert.deepEqual(clicks, [301, 300]);
    const taxes = Array.from(document.querySelectorAll('[title*="command zone casts"]'));
    assert.deepEqual(taxes.map((node) => node.textContent), ['Jenny Flint +2', 'Madame Vastra +4']);
    assert.equal(document.querySelector('[title*="No maximum hand size"]')?.textContent, 'Emblem');
    render(<PlayerArea {...props} compactPiles />);
    act(() => button('.cmd-chip.is-playable').click());
    assert.deepEqual(clicks, [301, 300]);
    assert.deepEqual(piles, ['command']);
    render(<PileViewerModal title="Command Zone" objects={partners} catalog={catalog} mySeat={0}
      isRulesActive playableCardIds={playableCardIds} onRulesCardClick={props.onRulesCardClick}
      onCommand={() => 0} onClose={() => {}} onPickTargetObject={() => {}} />);
    act(() => button('.pile-card-item:nth-child(2) .primary').click());
    assert.deepEqual(clicks, [301, 300, 301]);
  });

  it('keeps 11 and 10 separate and credits a stolen commander to its owner', () => {
    const target = { ...player, command: [partners[0]], commander_damage: [
      { commander_name: 'Madame Vastra', from_seat: player.seat, damage: 11 },
      { commander_name: 'Other commander', from_seat: other.seat, damage: 10 },
    ] };
    const thief = { ...opponent, battlefield: [{ ...partners[1], controller: other.seat }] };
    render(<PlayerDetailsModal player={target} allPlayers={[target, thief]} catalog={catalog}
      canEdit={false} onClose={() => {}} onCommand={() => {}} />);
    const rows = Array.from(document.querySelectorAll('.modal-list-row'), (r) => r.textContent ?? '');
    const stolen = rows.filter((text) => text.includes('Vastra'));
    assert.equal(stolen.length, 1);
    assert.ok(stolen[0].includes(target.name) && stolen[0].includes('11'));
    assert.ok(rows.some((row) => row.includes('Other commander') && row.includes('10')));
    assert.equal(document.querySelector('.modal-list-row.is-lethal'), null);
  });
});
