// Native Node 26 TypeScript protocol contract tests.
// Verifies bidirectional OCaml <-> TypeScript JSON wire compatibility against
// fixtures emitted directly by Quadrille's ppx_yojson_conv serializers.

// @ts-ignore -- @types/node is not in web/devDependencies; Node 26 provides built-in node:* modules at runtime.
import { describe, it } from 'node:test';
// @ts-ignore -- built-in Node 26 module
import assert from 'node:assert/strict';
// @ts-ignore -- built-in Node 26 module
import { spawnSync } from 'node:child_process';
// @ts-ignore -- built-in Node 26 module
import { existsSync } from 'node:fs';
// @ts-ignore -- built-in Node 26 module
import { dirname, resolve } from 'node:path';
// @ts-ignore -- built-in Node 26 module
import { fileURLToPath } from 'node:url';

import {
  ALL_STEPS,
  BOARD_LOGICAL_COLS,
  BOARD_LOGICAL_ROWS,
  activeFace,
  cmd,
  detectLegacyPercentCoords,
  faceImageUrl,
  formatCompileStage,
  formatCompiledRulesStatus,
  formatStandingYield,
  makeTokenCardRef,
  normalizeBoardPosition,
  resolveCard,
  viewerSeat,
} from '../protocol.ts';
import type {
  AutoPassMode,
  BotControlAction,
  BotEngine,
  BotPersona,
  CardRef,
  ClientMsg,
  Command,
  CompileStage,
  CompiledRulesStatus,
  RevealAudience,
  RulesAction,
  RulesStandingYield,
  TableEvent,
  VisibleObject,
} from '../protocol.ts';
import {
  OCAML_CLIENT_MSG_FIXTURES,
  OCAML_COMMAND_FIXTURES,
  OCAML_RULES_ACTION_FIXTURES,
  OCAML_RULES_PROMPT_FIXTURES,
  OCAML_SERVER_MSG_FIXTURES,
  OCAML_TABLE_EVENT_FIXTURES,
} from './ocaml_wire_fixtures.generated.ts';

function uniqueTags(items: ReadonlyArray<readonly [string, ...unknown[]]>): Set<string> {
  return new Set(items.map((item) => item[0]));
}

describe('OCaml-generated wire fixture coverage', () => {
  it('covers every ServerMsg, ClientMsg, Command, WireTableEvent, RulesPrompt, and RulesAction constructor', () => {
    assert.equal(uniqueTags(OCAML_SERVER_MSG_FIXTURES).size, 12);
    assert.equal(uniqueTags(OCAML_CLIENT_MSG_FIXTURES).size, 20);
    assert.equal(uniqueTags(OCAML_COMMAND_FIXTURES).size, 59);
    assert.equal(uniqueTags(OCAML_TABLE_EVENT_FIXTURES).size, 13);
    assert.equal(uniqueTags(OCAML_RULES_PROMPT_FIXTURES).size, 5);
    assert.equal(uniqueTags(OCAML_RULES_ACTION_FIXTURES).size, 6);

    const recoveryKinds = new Set(
      OCAML_SERVER_MSG_FIXTURES.flatMap((m) =>
        m[0] === 'Rules_state' && m[1].recovery_notice ? [m[1].recovery_notice.kind[0]] : [],
      ),
    );
    assert.equal(recoveryKinds.size, 3, 'expected all 3 RoomRecoveryKind variants in fixtures');

    const openingPrompts = OCAML_RULES_PROMPT_FIXTURES.filter((p) => p[0] === 'Opening_hand');
    assert.ok(openingPrompts.length >= 2, 'expected both Decide and Bottom Opening_hand fixtures');

    // Compile-time & runtime check: WireTableEvent is structurally assignable to TableEvent.
    const tableEvents: TableEvent[] = OCAML_TABLE_EVENT_FIXTURES;
    assert.equal(tableEvents.length, OCAML_TABLE_EVENT_FIXTURES.length);
  });

  it('includes non-empty CounterMap, CardCatalogEntry, and 2-face MDFC fixtures from OCaml', () => {
    const viewMsg = OCAML_SERVER_MSG_FIXTURES.find((m) => m[0] === 'View');
    if (!viewMsg || viewMsg[0] !== 'View') {
      throw new Error('expected a View message in OCAML_SERVER_MSG_FIXTURES');
    }
    const payload = viewMsg[1];
    assert.ok((payload.card_catalog?.length ?? 0) >= 3);

    const catalog = new Map<number, CardRef>(
      (payload.card_catalog ?? []).map((entry) => [entry.card_id, entry.card]),
    );
    const mdfc = Array.from(catalog.values()).find((c) => c.faces.length === 2);
    if (!mdfc) {
      throw new Error('expected a 2-face MDFC card in OCaml card_catalog');
    }
    assert.equal(activeFace(mdfc, 0).name, 'Bala Ged Recovery');
    assert.equal(activeFace(mdfc, 1).name, 'Bala Ged Sanctuary');

    const p0 = payload.view.players[0];
    if (!p0) {
      throw new Error('expected player 0 in View fixture');
    }
    assert.ok(Object.keys(p0.counters).length > 0, 'expected non-empty player CounterMap');
    assert.ok(
      p0.battlefield.some((obj) => Object.keys(obj.counters).length > 0),
      'expected non-empty object CounterMap',
    );

    // Interned hand object resolves through card_catalog
    const internedObj = p0.hand[0];
    if (!internedObj) {
      throw new Error('expected an interned hand object in View fixture');
    }
    assert.equal(internedObj.card, null);
    assert.equal(resolveCard(internedObj, catalog)?.name, mdfc.name);

    // Spectator View fixture with null library_view & source_object_id: null Placeholder
    const spectatorView = OCAML_SERVER_MSG_FIXTURES.find(
      (m) => m[0] === 'View' && m[1].view.viewer[0] === 'Spectator',
    );
    if (!spectatorView || spectatorView[0] !== 'View') {
      throw new Error('expected a Spectator View fixture in OCAML_SERVER_MSG_FIXTURES');
    }
    assert.equal(spectatorView[1].view.library_view, null);
    assert.equal(payload.view.library_view?.cards[0].card.name, mdfc.name);
    for (const v of [payload.view, spectatorView[1].view]) {
      assert.equal(v.players[0].revealed_library_top, null);
      assert.equal(v.players[1].revealed_library_top?.name, 'Sol Ring');
    }
    const active = OCAML_SERVER_MSG_FIXTURES.find((m) => m[0] === 'Rules_state')![1];
    const topId = active.playable_library_top_id;
    assert.ok(topId != null && active.playable_card_ids.includes(topId));
    assert.ok(payload.view.castable_ids.includes(topId));
    assert.deepEqual(spectatorView[1].view.castable_ids, []);
    assert.ok(
      spectatorView[1].view.stack.some(
        (item) => item.kind[0] === 'Placeholder' && item.kind[1].source_object_id === null,
      ),
      'expected Placeholder with source_object_id === null in Spectator View',
    );

    // Finished draw Rules_state fixture (winner: null)
    const drawRulesState = OCAML_SERVER_MSG_FIXTURES.find(
      (m) => m[0] === 'Rules_state' && m[1].phase[0] === 'Finished' && m[1].phase[1].winner === null,
    );
    assert.ok(drawRulesState, 'expected Finished Rules_state fixture with winner === null');

    // All 12 Step variants and all 4 AutoPassMode variants appear in OCAML_COMMAND_FIXTURES
    const stepTags = new Set(
      OCAML_COMMAND_FIXTURES.filter((c) => c[0] === 'Set_step').map((c) => c[1].step[0]),
    );
    assert.equal(stepTags.size, 12, 'expected all 12 Step variants in OCAML_COMMAND_FIXTURES');
    const autoPassTags = new Set(
      OCAML_COMMAND_FIXTURES.filter((c) => c[0] === 'Set_auto_pass').map((c) => c[1].mode[0]),
    );
    assert.equal(autoPassTags.size, 4, 'expected all 4 AutoPassMode variants in OCAML_COMMAND_FIXTURES');
  });

  it('validates DeckCoverageSummary, Compile_missing_*, RulesSeatReadiness.coverage, and fast-mana game changers', () => {
    const importWithCov = OCAML_SERVER_MSG_FIXTURES.find(
      (m) => m[0] === 'Import_result' && m[1].coverage !== null && m[1].coverage !== undefined,
    );
    if (!importWithCov || importWithCov[0] !== 'Import_result') {
      throw new Error('expected Import_result fixture with non-null coverage');
    }
    const cov = importWithCov[1].coverage!;
    assert.equal(typeof cov.total_unique, 'number');
    assert.equal(typeof cov.catalog_covered, 'number');
    assert.ok(Array.isArray(cov.missing_catalog_cards));
    assert.ok(Array.isArray(cov.missing_rules_cards));
    assert.ok(Array.isArray(cov.partial_rules_cards));
    assert.equal(typeof cov.rules_runtime_compiled, 'number');
    assert.equal(typeof cov.sparky_configured, 'boolean');
    assert.equal(typeof cov.upgrade_webhook_configured, 'boolean');
    assert.ok(Array.isArray(cov.upgrade_requested_cards));
    assert.ok(Array.isArray(importWithCov[1].bracket?.permanent_fast_mana_game_changers));

    const rulesWithCov = OCAML_SERVER_MSG_FIXTURES.find(
      (m) =>
        m[0] === 'Rules_state' &&
        m[1].seats_readiness.some((s) => s.coverage !== null && s.coverage !== undefined),
    );
    if (!rulesWithCov || rulesWithCov[0] !== 'Rules_state') {
      throw new Error('expected Rules_state fixture with seat coverage');
    }
    const seat0 = rulesWithCov[1].seats_readiness[0];
    assert.ok(seat0?.coverage && seat0.coverage.total_unique > 0);

    const progressMsgs = OCAML_SERVER_MSG_FIXTURES.filter(
      (m): m is Extract<typeof m, ['Compile_missing_progress', unknown]> =>
        m[0] === 'Compile_missing_progress',
    );
    assert.ok(progressMsgs.length >= 6, 'expected Compile_missing_progress fixtures for every stage');
    const seenStages = new Set<string>();
    for (const pm of progressMsgs) {
      assert.equal(typeof pm[1].seq, 'number');
      assert.equal(typeof pm[1].completed, 'number');
      assert.equal(typeof pm[1].total, 'number');
      assert.ok(Array.isArray(pm[1].stage) && pm[1].stage.length === 1);
      seenStages.add(pm[1].stage[0]);
    }
    assert.deepEqual(
      Array.from(seenStages).sort(),
      ['Compiling', 'Complete', 'Fetching_rulings', 'Persisting', 'Queued', 'Validating'],
    );

    const resultMsg = OCAML_SERVER_MSG_FIXTURES.find((m) => m[0] === 'Compile_missing_result');
    if (!resultMsg || resultMsg[0] !== 'Compile_missing_result') {
      throw new Error('expected Compile_missing_result fixture');
    }
    assert.ok(resultMsg[1].results.length >= 5, 'expected CompiledCardReport fixtures for every status');
    const seenStatuses = new Set<string>();
    for (const report of resultMsg[1].results) {
      assert.equal(typeof report.card_name, 'string');
      assert.equal(typeof report.catalog_added, 'boolean');
      assert.ok(Array.isArray(report.catalog_roles));
      assert.ok(Array.isArray(report.rules_status) && report.rules_status.length === 1);
      seenStatuses.add(report.rules_status[0]);
      assert.equal(typeof report.summary, 'string');
      assert.ok(Array.isArray(report.warnings));
    }
    assert.deepEqual(
      Array.from(seenStatuses).sort(),
      ['Builtin', 'Failed', 'Full', 'Partial', 'Skipped'],
    );
    assert.ok(resultMsg[1].updated_coverage !== null && resultMsg[1].updated_coverage !== undefined);
    assert.ok(Array.isArray(resultMsg[1].updated_bracket?.permanent_fast_mana_game_changers));

    const upgradeMsg = OCAML_SERVER_MSG_FIXTURES.find((m) => m[0] === 'Engine_upgrade_result');
    if (!upgradeMsg || upgradeMsg[0] !== 'Engine_upgrade_result') {
      throw new Error('expected Engine_upgrade_result fixture');
    }
    assert.ok(Array.isArray(upgradeMsg[1].submitted_cards));
    assert.ok(Array.isArray(upgradeMsg[1].already_requested_cards));
    assert.equal(typeof upgradeMsg[1].message, 'string');
  });
});

describe('protocol.ts helpers', () => {
  it('ALL_STEPS has all 12 MTG steps in turn order', () => {
    assert.equal(ALL_STEPS.length, 12);
    assert.equal(ALL_STEPS[0]?.key, 'Untap');
    assert.equal(ALL_STEPS[ALL_STEPS.length - 1]?.key, 'Cleanup');
    assert.equal(new Set(ALL_STEPS.map((s) => s.key)).size, 12);
  });

  it('viewerSeat extracts seat number or null for spectator', () => {
    assert.equal(viewerSeat(['Seat', 0]), 0);
    assert.equal(viewerSeat(['Seat', 3]), 3);
    assert.equal(viewerSeat(['Spectator']), null);
  });

  it('formatStandingYield formats every variant and null', () => {
    assert.equal(formatStandingYield(null), '');
    assert.equal(formatStandingYield(['Until_my_turn']), 'Until my turn');
    assert.equal(formatStandingYield(['Until_combat']), 'Until combat');
    assert.equal(formatStandingYield(['Wake_on_high_leverage']), 'Smart yield');
  });

  it('formatCompiledRulesStatus and formatCompileStage format every algebraic constructor', () => {
    const allStatuses: CompiledRulesStatus[] = [
      ['Builtin'],
      ['Full'],
      ['Partial'],
      ['Failed'],
      ['Skipped'],
    ];
    assert.deepEqual(
      allStatuses.map((s) => formatCompiledRulesStatus(s)),
      ['Built-in', 'Full', 'Partial', 'Failed', 'Skipped'],
    );

    const allStages: CompileStage[] = [
      ['Queued'],
      ['Fetching_rulings'],
      ['Compiling'],
      ['Validating'],
      ['Persisting'],
      ['Complete'],
    ];
    assert.equal(formatCompileStage(null), 'Forging');
    assert.deepEqual(
      allStages.map((st) => formatCompileStage(st)),
      ['Warming anvil', 'Fetching rulings', 'Forging', 'Validating', 'Saving', 'Complete'],
    );
  });

  it('makeTokenCardRef, activeFace, faceImageUrl, and resolveCard behave consistently', () => {
    const token = makeTokenCardRef({
      name: 'Saproling',
      type_line: 'Token Creature — Saproling',
      oracle_text: '',
      power: ' 1 ',
      toughness: ' 1 ',
    });
    assert.equal(token.is_token, true);
    assert.equal(token.is_permanent, true);
    assert.equal(token.is_land, false);
    assert.equal(token.power, '1');
    assert.equal(token.toughness, '1');
    assert.equal(token.faces.length, 1);
    assert.equal(activeFace(token, 0).name, 'Saproling');
    assert.equal(activeFace(token, 99).name, 'Saproling');

    const landToken = makeTokenCardRef({
      name: 'Wastes Token',
      type_line: 'Token Land',
      oracle_text: '{T}: Add {C}.',
    });
    assert.equal(landToken.is_land, true);
    assert.equal(landToken.power, null);

    const noFacesCard: CardRef = { ...token, faces: [] };
    assert.equal(activeFace(noFacesCard, 0).name, 'Saproling');

    const face = {
      ...token.faces[0],
      image_uri: 'https://example.test/normal.jpg',
      image_uri_small: 'https://example.test/small.jpg',
      image_uri_large: 'https://example.test/large.jpg',
    };
    assert.equal(faceImageUrl(face, 'small'), 'https://example.test/small.jpg');
    assert.equal(faceImageUrl(face, 'normal'), 'https://example.test/normal.jpg');
    assert.equal(faceImageUrl(face, 'large'), 'https://example.test/large.jpg');
    assert.equal(faceImageUrl(null, 'normal'), null);

    const catalog = new Map<number, CardRef>([[7, token]]);
    assert.equal(resolveCard({ card: landToken, card_id: 7 }, catalog)?.name, 'Wastes Token');
    assert.equal(resolveCard({ card: null, card_id: 7 }, catalog)?.name, 'Saproling');
    assert.equal(resolveCard({ card: null, card_id: 999 }, catalog), null);
    assert.equal(resolveCard(null, catalog), null);
  });

  it('detectLegacyPercentCoords and normalizeBoardPosition handle logical and legacy coords', () => {
    const baseObj: VisibleObject = {
      id: 1,
      card: null,
      owner: 0,
      controller: 0,
      zone: ['Battlefield', 0],
      tapped: false,
      prepared_spell: null,
      does_not_untap: false,
      face_down: false,
      active_face: 0,
      flipped: false,
      counters: {},
      attached_to: null,
      note: '',
      position: { x: 4, y: 2 },
      is_commander: false,
      revealed_to_all: false,
      revealed_to_seats: [],
    };
    assert.equal(detectLegacyPercentCoords([baseObj]), false);
    assert.equal(
      detectLegacyPercentCoords([{ ...baseObj, position: { x: 50, y: 2 } }]),
      true,
    );
    assert.equal(
      detectLegacyPercentCoords([{ ...baseObj, position: { x: 2, y: 20 } }]),
      true,
    );

    assert.deepEqual(normalizeBoardPosition({ x: -5, y: 99 }, false), {
      x: 0,
      y: BOARD_LOGICAL_ROWS - 0.4,
    });
    assert.deepEqual(normalizeBoardPosition({ x: 50, y: 50 }, true), {
      x: 0.5 * BOARD_LOGICAL_COLS,
      y: 0.5 * BOARD_LOGICAL_ROWS,
    });
    assert.deepEqual(normalizeBoardPosition({ x: 100, y: 100 }, true), {
      x: BOARD_LOGICAL_COLS - 0.8,
      y: BOARD_LOGICAL_ROWS - 0.6,
    });
  });
});

describe('Bidirectional TS -> OCaml ClientMsg decoding', () => {
  it('encodes every cmd builder and every ClientMsg variant and decodes them via OCaml Protocol.decode_client_msg', () => {
    const sampleToken = makeTokenCardRef({
      name: 'Treasure',
      type_line: 'Token Artifact — Treasure',
      oracle_text: '{T}, Sacrifice this artifact: Add one mana of any color.',
    });

    const cmdInvokers: Record<keyof typeof cmd, () => Command> = {
      moveObject: () =>
        cmd.moveObject(42, ['Battlefield', { seat: 0, position: { x: 2.5, y: 1.5 } }], false),
      moveFromLibrary: () => cmd.moveFromLibrary(0, 0, ['Hand', 0], null),
      reorderLibraryTop: () => cmd.reorderLibraryTop(0, [2, 0, 1]),
      movePosition: () => cmd.movePosition(42, { x: 4.0, y: 2.0 }),
      movePositions: () =>
        cmd.movePositions([
          [42, { x: 1.0, y: 1.0 }],
          [43, { x: 3.0, y: 2.0 }],
        ]),
      bringToFront: () => cmd.bringToFront(42),
      reorderHand: () => cmd.reorderHand([43, 44, 45]),
      setStackCount: () => cmd.setStackCount(200, 4),
      declareAttackers: () => cmd.declareAttackers([42, 50], 1),
      draw: () => cmd.draw(0, 2),
      shuffle: () => cmd.shuffle(0),
      mill: () => cmd.mill(0, 3),
      lookTopLibrary: () => cmd.lookTopLibrary(4),
      searchLibrary: () => cmd.searchLibrary(),
      closeLibraryView: () => cmd.closeLibraryView(),
      revealObjects: () => cmd.revealObjects([43], ['Everyone']),
      revealHand: () => cmd.revealHand(['Seats', [1, 2]]),
      hideReveal: () => cmd.hideReveal(43),
      tap: () => cmd.tap(42),
      untap: () => cmd.untap(42),
      untapAll: () => cmd.untapAll(0),
      setDoesNotUntap: () => cmd.setDoesNotUntap(42, true),
      setObjectCounter: () => cmd.setObjectCounter(42, '+1/+1', 3),
      adjustObjectCounter: () => cmd.adjustObjectCounter(42, '+1/+1', -1),
      setPlayerCounter: () => cmd.setPlayerCounter(0, 'poison', 2),
      adjustPlayerCounter: () => cmd.adjustPlayerCounter(0, 'energy', 1),
      setLife: () => cmd.setLife(0, 40),
      adjustLife: () => cmd.adjustLife(0, -3),
      adjustCommanderDamage: () =>
        cmd.adjustCommanderDamage(0, 1, 'Prosper, Tome-Bound', 4, true),
      adjustCommanderCasts: () => cmd.adjustCommanderCasts(0, 'Prosper, Tome-Bound', 1),
      createToken: () => cmd.createToken(sampleToken, 2, { x: 5.0, y: 1.0 }),
      copyObject: () => cmd.copyObject(42, null),
      removeToken: () => cmd.removeToken(200),
      attach: () => cmd.attach(42, 50),
      detach: () => cmd.detach(42),
      setFaceDown: () => cmd.setFaceDown(42, true),
      transform: () => cmd.transform(43),
      flip: () => cmd.flip(44),
      changeController: () => cmd.changeController(42, 1),
      setNote: () => cmd.setNote(42, 'Exiled with Prosper'),
      cast: () => cmd.cast(43, [['Object', 42], ['Player', 1]]),
      addStackPlaceholder: () =>
        cmd.addStackPlaceholder('EtB Trigger', 42, [['Stack_item', 101]]),
      addTargetArrow: () => cmd.addTargetArrow(['Object', 42], ['Player', 1]),
      removeTargetArrow: () => cmd.removeTargetArrow(['Stack_item', 101], ['Object', 42]),
      clearArrows: () => cmd.clearArrows(),
      passPriority: () => cmd.passPriority(),
      reopenPriority: () => cmd.reopenPriority(),
      setAutoPass: () => cmd.setAutoPass(['Until_end_of_turn']),
      resolveTopOfStack: () => cmd.resolveTopOfStack(),
      counterStackItem: () => cmd.counterStackItem(101),
      nextStep: () => cmd.nextStep(),
      setStep: () => cmd.setStep(['Declare_attackers']),
      endTurn: () => cmd.endTurn(),
      mulligan: () => cmd.mulligan(true),
      rollDie: () => cmd.rollDie(20),
      flipCoin: () => cmd.flipCoin(),
      chat: () => cmd.chat('Good game!'),
      undo: () => cmd.undo(),
    };

    const messages: ClientMsg[] = [];
    let seq = 1;
    const nextSeq = (): number => seq++;

    // Call EVERY command builder function dynamically via Object.entries(cmd)
    const cmdEntries = Object.entries(cmd) as Array<[keyof typeof cmd, (...args: never[]) => Command]>;
    assert.equal(cmdEntries.length, 58, 'expected 58 command builders in cmd');
    for (const [key] of cmdEntries) {
      const invoker = cmdInvokers[key];
      assert.ok(invoker, `missing test invoker for cmd.${key}`);
      messages.push(['Command', { seq: nextSeq(), command: invoker() }]);
    }

    // Also include Load_deck (the 59th Command variant, constructed directly rather than via cmd)
    messages.push([
      'Command',
      {
        seq: nextSeq(),
        command: [
          'Load_deck',
          {
            commanders: [],
            mainboard: [sampleToken],
            shuffle_and_draw_opening: true,
          },
        ],
      },
    ]);

    // Round-trip all 12 Step names
    messages.push(
      ...ALL_STEPS.map(
        (s): ClientMsg => ['Command', { seq: nextSeq(), command: cmd.setStep([s.key]) }],
      ),
    );

    // Round-trip all 4 AutoPassMode variants
    const allAutoPassModes: AutoPassMode[] = [
      ['Off'],
      ['Until_stack_changes'],
      ['Until_end_of_turn'],
      ['Until_my_next_turn'],
    ];
    messages.push(
      ...allAutoPassModes.map(
        (mode): ClientMsg => ['Command', { seq: nextSeq(), command: cmd.setAutoPass(mode) }],
      ),
    );

    // Round-trip both RevealAudience variants
    const allRevealAudiences: RevealAudience[] = [['Everyone'], ['Seats', [0, 2]]];
    messages.push(
      ...allRevealAudiences.map(
        (audience): ClientMsg => [
          'Command',
          { seq: nextSeq(), command: cmd.revealObjects([43], audience) },
        ],
      ),
    );

    const allStandingYields: RulesStandingYield[] = [
      ['Until_my_turn'],
      ['Until_combat'],
      ['Wake_on_high_leverage'],
    ];

    const allRulesActions: RulesAction[] = [
      ['Pass', {}],
      ['Pass', { standing_yield: null }],
      ...allStandingYields.map((standing_yield): RulesAction => ['Pass', { standing_yield }]),
      ['Choose_legal_index', { index: 0 }],
      ['Choose_with_mana', { index: 0, leave_open: [['U'], ['U']] }],
      ['Declare_attackers', { assignments: [{ attacker: 21, defender: 1 }] }],
      ['Declare_blockers', { assignments: [{ blocker: 31, attacker: 21 }] }],
      ['Choose_option_indices', { indices: [0, 2] }],
    ];

    const allBotPersonas: BotPersona[] = [
      ['Politician'],
      ['Archenemy'],
      ['Timmy'],
      ['Control'],
    ];
    const allBotEngines: BotEngine[] = [['Heuristic'], ['Sparky_llm']];
    const allBotControlActions: BotControlAction[] = [['Pause'], ['Resume'], ['Remove']];

    const extraClientMsgs: ClientMsg[] = [
      ['Hello', { room: 'pod-1', name: 'Alice' }],
      [
        'Hello',
        {
          room: 'pod-1',
          name: 'Alice',
          token: 'tok_xyz',
          max_seats: 4,
          as_spectator: false,
        },
      ],
      [
        'Import_deck',
        { seq: nextSeq(), decklist_text: '1 Sol Ring\n1 Island', shuffle_and_draw_opening: true },
      ],
      ...allBotPersonas.map(
        (persona, idx): ClientMsg => [
          'Add_bot',
          {
            seq: nextSeq(),
            name: idx % 2 === 1 ? `Bot-${persona[0]}` : undefined,
            persona,
            engine: allBotEngines[idx % allBotEngines.length]!,
            deck:
              idx % 2 === 0
                ? ['Preset', { preset_id: 'prosper' }]
                : ['Custom_decklist', { decklist_text: '1 Sol Ring' }],
            spark_host: idx % 2 === 1 ? 'http://localhost:11434' : undefined,
          },
        ],
      ),
      ...allBotControlActions.map(
        (action): ClientMsg => ['Control_bot', { seq: nextSeq(), seat: 1, action }],
      ),
      ['List_bot_presets', { seq: nextSeq() }],
      ['Set_rules_mode', { seq: nextSeq(), mode: ['Rules_enforced'] }],
      ['Init_rules_mode', { seq: nextSeq(), mode: ['Manual'] }],
      ['Load_preset_deck', { seq: nextSeq(), preset_id: 'prosper' }],
      ['Fill_bots_and_start_rules', { seq: nextSeq(), engine: ['Heuristic'] }],
      ['Fill_bots_and_start_rules', { seq: nextSeq(), engine: ['Sparky_llm'] }],
      ['Start_rules_game', { seq: nextSeq() }],
      ['Start_rules_game', { seq: nextSeq(), seed: null }],
      ['Start_rules_game', { seq: nextSeq(), seed: 42 }],
      ['Preview_payment', { seq: nextSeq(), decision_id: 12, payment: { index: 0, leave_open: [['G']] } }],
      ...allRulesActions.map(
        (action): ClientMsg => ['Rules_action', { seq: nextSeq(), decision_id: 12, action }],
      ),
      ['Set_rules_standing_yield', { seq: nextSeq() }],
      ['Set_rules_standing_yield', { seq: nextSeq(), standing_yield: null }],
      ...allStandingYields.map(
        (standing_yield): ClientMsg => [
          'Set_rules_standing_yield',
          { seq: nextSeq(), standing_yield },
        ],
      ),
      ['Set_rules_hold_priority', { seq: nextSeq(), hold_priority: true }],
      ['Set_max_seats', { seq: nextSeq(), max_seats: 4 }],
      [
        'Compile_missing_cards',
        { seq: nextSeq(), compile_catalog: true, compile_rules: true, target_seat: null },
      ],
      [
        'Compile_missing_cards',
        { seq: nextSeq(), compile_catalog: true, compile_rules: false, target_seat: 0 },
      ],
      ['Request_engine_upgrade', { seq: nextSeq(), target_seat: null }],
      ['Request_engine_upgrade', { seq: nextSeq(), target_seat: 0 }],
      ['Reset_to_rules_lobby', { seq: nextSeq() }],
      ['Ping', { ts: 1700000000 }],
    ];

    messages.push(...extraClientMsgs);
    assert.equal(uniqueTags(messages).size, 20, 'expected all 20 ClientMsg variants');

    const ndjson = messages.map((m) => JSON.stringify(m)).join('\n') + '\n';

    const thisDir = dirname(fileURLToPath(import.meta.url));
    const webDir = resolve(thisDir, '../..');
    const repoRoot = resolve(webDir, '..');
    const builtExe = resolve(repoRoot, '_build/default/test/table_server/gen_wire_fixtures.exe');

    const runResult: { status: number | null; stdout: string; stderr: string; error?: Error } =
      existsSync(builtExe)
        ? spawnSync(builtExe, ['--verify-client-jsonl'], {
            cwd: repoRoot,
            input: ndjson,
            encoding: 'utf8',
          })
        : spawnSync(
            'opam',
            [
              'exec',
              '--switch=oxcaml',
              '--',
              'dune',
              'exec',
              'test/table_server/gen_wire_fixtures.exe',
              '--',
              '--verify-client-jsonl',
            ],
            {
              cwd: repoRoot,
              input: ndjson,
              encoding: 'utf8',
            },
          );

    assert.ifError(runResult.error);
    assert.equal(
      runResult.status,
      0,
      `OCaml Protocol.decode_client_msg rejected TS ClientMsg payload:\n${runResult.stderr}`,
    );
  });
});
