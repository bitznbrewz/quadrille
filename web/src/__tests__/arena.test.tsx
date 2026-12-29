import assert from 'node:assert/strict';
import { test, type TestContext } from 'node:test';
import { act } from 'react';
import { mountTable } from './mountTable';
import { OCAML_SERVER_MSG_FIXTURES } from './ocaml_wire_fixtures.generated';
import { camera, planeStyle, stageShape } from '../arena/projection';
import { manaColors } from '../arena/model';
import type {
  CardRef,
  ClientMsg,
  PaymentPreview,
  RulesLegalChoice,
  RulesStateView,
  RulesTarget,
  TableView,
  VisibleObject,
} from '../protocol';

const source = OCAML_SERVER_MSG_FIXTURES.find((m) => m[0] === 'View' && m[1].view.viewer[0] === 'Seat')!;
if (source[0] !== 'View') throw new Error('Missing seated view');
const data = source[1];
const active = OCAML_SERVER_MSG_FIXTURES.find((m) => m[0] === 'Rules_state')![1];
const base = data.view.players[0];
const instant: CardRef = {
  ...data.card_catalog![0].card,
  faces: [],
  name: 'Counterspell',
  mana_cost: '{U}{U}',
};
const sorcery = { ...instant, name: 'Ponder', mana_cost: '{U}' };
const land = { ...instant, is_land: true, name: 'Island', mana_cost: '' };
const creature = { ...instant, type_line: 'Creature', power: '3', toughness: '3', name: 'Beast' };
const obj = (id: number, card: CardRef, who: number = 0, hand = false): VisibleObject => ({
  ...base.hand[0],
  id,
  card,
  card_id: null,
  active_face: 0,
  owner: who,
  controller: who,
  zone: [hand ? 'Hand' : 'Battlefield', who],
});
const seats = [0, 1, 2, 3].map((n) => ({
  ...base,
  seat: n,
  name: ['Alex', 'Bea', 'Cal', 'Dia'][n],
  command: [],
  graveyard: [],
  exile: [],
  revealed_library_top: null,
  hand: n === 0 ? [obj(11, instant, 0, true), obj(12, sorcery, 0, true)] : [],
  battlefield: n === 0 ? [obj(21, land), obj(22, creature), obj(23, creature)] : [obj(100 + n, creature, n)],
}));
const game: TableView = {
  ...data.view,
  turn_number: 1,
  active_player: 1,
  players: seats,
  stack: [],
  library_view: null,
  arrows: [],
  alerts: [],
};
function cast(
  index: number,
  target: RulesTarget | null = null,
  card_id = 12,
  card_name = 'Ponder',
): RulesLegalChoice {
  return {
    index,
    kind: [
      'Cast_spell',
      { card_id, card_name, from_command_zone: false, effective_mana_value: 1, target },
    ],
    description: 'Cast ' + card_name,
  };
}
const priority = (choices: RulesLegalChoice[]): RulesStateView['pending_prompt'] => ['Priority', { choices }];

async function start(t: TestContext, angle?: string) {
  const { sockets, document, window, tableStore, cleanup } = await mountTable();
  t.after(cleanup);
  if (angle != null) window.localStorage.setItem('quadrille-table:observatory:angle', angle);
  const socket = sockets[0];
  const view = (patch: Partial<TableView> = {}) =>
    act(() => socket.receive(['View', { ...data, view: { ...game, ...patch } }]));
  const rules = (
    decision_id: number | null,
    pending_prompt: RulesStateView['pending_prompt'],
    patch: Partial<RulesStateView> = {},
  ) =>
    act(() =>
      socket.receive([
        'Rules_state',
        {
          ...active,
          awaiting_seat: pending_prompt ? 0 : 1,
          decision_id,
          pending_prompt,
          mulligan_status: [],
          my_standing_yield: null,
          playable_library_top_id: null,
          combat: { attackers: [], blockers: [] },
          ...patch,
        },
      ]),
    );
  const button = (selector: string) => {
    const el = document.querySelector<HTMLButtonElement>(selector);
    assert.ok(el, 'Missing ' + selector);
    return el;
  };
  const click = (selector: string) => act(() => button(selector).click());
  const sent = () => socket.sent.map((v) => JSON.parse(v) as ClientMsg).filter((m) => m[0] !== 'Hello');
  const reply = (seq: number, decision_id: number, patch: Partial<PaymentPreview> = {}) =>
    act(() =>
      socket.receive([
        'Payment_preview',
        {
          seq,
          decision_id,
          preview: {
            tapped: [21],
            spent: [],
            life_paid: 0,
            open_sources: 2,
            needs_choice: false,
            is_activation: false,
            ...patch,
          },
        },
      ]),
    );
  act(() => {
    socket.onopen?.();
    socket.receive(['Welcome', { room: 'pod-42', viewer: ['Seat', 0], token: 'seat-0', max_seats: 4 }]);
  });
  view();
  rules(4, priority([cast(3)]));
  return { window, socket, sockets, document, tableStore, button, click, view, rules, reply, sent };
}

const cool = '#39ccff', hot = '#ff7139';

async function startWires(t: TestContext) {
  const table = await start(t, '0');
  const { window, document, button } = table;
  // jsdom has no layout. Give the anchors distinct positions even when a spell
  // switches from the targeting ribbon to the payment ribbon.
  const positions: Record<string, [number, number]> = {
    spell: [400, 300],
    p22: [100, 500],
    p23: [700, 500],
    p101: [300, 100],
    seat1: [0, 100],
    'stack-card-58': [800, 100],
    stackNav: [900, 100],
  };
  t.mock.method(window.HTMLElement.prototype, 'getBoundingClientRect', function (this: HTMLElement) {
    if (this.id === 'arena') return new window.DOMRect(0, 0, 1024, 768);
    const at = positions[this.id];
    return at ? new window.DOMRect(...at, 100, 100) : new window.DOMRect();
  });
  const move = (from: string | null, to: string | null) => act(() => {
    button(from ?? to!).dispatchEvent(new window.PointerEvent(from ? 'pointerout' : 'pointerover', {
      bubbles: true, pointerType: 'mouse', relatedTarget: from && to ? button(to) : null,
    }));
  });
  const wires = () => Array.from(document.querySelectorAll('#curve g > path:first-child'), (path) => {
    const d = path.getAttribute('d')!.split(' ');
    return [d[0], d.at(-1), path.getAttribute('stroke')];
  });
  return { ...table, move, wires };
}

test('one focused opponent, full hand and shared perspective across sizes', async (t) => {
  const { document, button, click, view } = await start(t);
  assert.equal(document.querySelectorAll('#roster .seat').length, 3);
  assert.ok(button('#opField #p101'));
  assert.equal(document.querySelector('#p102'), null);
  assert.equal(document.querySelectorAll('#hand .piece').length, 2);
  assert.match(button('#tablePlane').style.transform, /rotateX\(39deg\)/);
  assert.equal(button('#tablePlane').style.transform, button('#inlayPlane').style.transform);
  click('#seat2');
  assert.ok(button('#opField #p102'));
  view({ active_player: 3 });
  assert.ok(button('#opField #p102'));
  click('#pin');
  assert.ok(button('#opField #p103'));
  for (const [w, h] of [
    [1720, 1320],
    [390, 800],
    [932, 393],
  ]) {
    const c = camera(w, h, 14, 39);
    const { edge, seatY, chart } = stageShape(c);
    const [x, y] = chart(133, 329);
    assert.ok(Math.abs(edge - x) < 0.001 && Math.abs(y - seatY) < 0.001);
    assert.equal(planeStyle(c).transformOrigin, `${c.x0}px ${c.y0}px`);
  }
});

test('a corrupt saved tilt uses the default camera for both cards and scenery', async (t) => {
  const { button } = await start(t, 'invalid');
  assert.match(button('#tablePlane').style.transform, /rotateX\(39deg\)/);
  assert.equal(button('#tablePlane').style.transform, button('#inlayPlane').style.transform);
});

test('the held card reserves its colored mana, and preview never casts or advances', async (t) => {
  const { window, button, click, rules, reply, sent } = await start(t);
  act(() => {
    button('#hand-card-11').dispatchEvent(new window.MouseEvent('contextmenu', { bubbles: true }));
  });
  click('#hand-card-12');
  assert.deepEqual(sent(), [
    ['Preview_payment', { seq: 1, decision_id: 4, payment: { index: 3, leave_open: [['U'], ['U']] } }],
  ]);
  assert.ok(button('#action .major').disabled);
  reply(1, 4);
  assert.ok(button('#p21.selected .chosen'));
  rules(4, priority([cast(3)]));
  assert.equal(sent().length, 1);
  click('#action .major');
  assert.deepEqual(sent()[1], [
    'Rules_action',
    { seq: 2, decision_id: 4, action: ['Choose_with_mana', { index: 3, leave_open: [['U'], ['U']] }] },
  ]);
  assert.ok(button('#action .major').disabled);
  assert.deepEqual(manaColors({ ...instant, mana_cost: '{3}{G/U}{W}{B/P}{R}' }), ['W', 'R']);
});

test('cancelled, rejected, and old payment replies cannot enable a new cast', async (t) => {
  const { socket, button, click, rules, reply, sent, document } = await start(t);
  click('#hand-card-12');
  click('#middle .close');
  click('#hand-card-12');
  reply(1, 4);
  assert.ok(button('#action .major').disabled);
  act(() => socket.receive(['Error', { seq: 2, message: 'Reserved mana unavailable' }]));
  assert.ok(button('#action .major').disabled);
  assert.match(document.body.textContent!, /Reserved mana unavailable/);
  click('#middle .close');
  click('#hand-card-12');
  rules(8, priority([cast(17)]));
  reply(3, 4);
  assert.equal(document.querySelector('#middle .review'), null);
  click('#hand-card-12');
  reply(4, 8);
  click('#action .major');
  assert.deepEqual(sent().at(-1), [
    'Rules_action',
    { seq: 5, decision_id: 8, action: ['Choose_legal_index', { index: 17 }] },
  ]);
});

test('target hover moves the wire and zoom without resolving the board again', async (t) => {
  const { click, view, rules, move, wires, tableStore, document, button } = await startWires(t);
  const permanent = { ...obj(22, creature), card: null, card_id: data.card_catalog![0].card_id };
  view({ players: seats.map((p) => p.seat === 0 ? { ...p, battlefield: [permanent, obj(23, creature)] } : p) });
  const reads = t.mock.method(tableStore.getViewSnap().catalog, 'get');
  rules(8, priority([cast(8, ['Permanent', 22]), cast(9, ['Permanent', 23]), cast(10, ['Player', 1])]));
  click('#hand-card-12');
  assert.ok(reads.mock.callCount() > 0);
  reads.mock.resetCalls();
  move(null, '#p22');
  assert.deepEqual(wires(), [['M418,388', '150,499', cool]]);
  assert.equal(button('.card-zoom img').getAttribute('alt'), data.card_catalog![0].card.name);
  move('#p22', '#p23');
  assert.deepEqual(wires(), [['M482,388', '750,499', cool]]);
  assert.equal(button('.card-zoom-meta .card-zoom-title-row span').textContent, creature.name);
  move('#p23', '#seat1');
  assert.deepEqual(wires(), [['M406,349', '95,151', cool]]);
  assert.equal(document.querySelector('.card-zoom'), null);
  move('#seat1', null);
  assert.deepEqual(wires(), []);
  assert.equal(reads.mock.callCount(), 0);
  move(null, '#p22');
  click('#p22');
  assert.deepEqual(wires(), [['M418,388', '150,499', hot]]);
  assert.equal(document.querySelector('.card-zoom'), null);
  move('#p22', null);
  assert.deepEqual(wires(), [['M418,388', '150,499', hot]]);
});

test('hover follows the camera and repeated prompt, then clears on cancel or a new decision', async (t) => {
  const { click, rules, move, wires, window, button } = await startWires(t);
  const prompt = priority([cast(8, ['Permanent', 22])]);
  rules(8, prompt);
  click('#hand-card-12');
  move(null, '#p22');
  rules(8, prompt);
  assert.deepEqual(wires(), [['M418,388', '150,499', cool]]);
  act(() => {
    button('#pitch').dispatchEvent(new window.MouseEvent('dblclick', { bubbles: true }));
  });
  const { x0, k } = camera(window.innerWidth, window.innerHeight, 14, 39);
  const x = 150 + (150 - x0) * k * 100 * -0.45;
  assert.deepEqual(wires(), [['M418,388', x + ',499', cool]]);
  click('#middle .close');
  assert.deepEqual(wires(), []);
  click('#hand-card-12');
  assert.deepEqual(wires(), []);
  move(null, '#p22');
  assert.equal(wires().length, 1);
  rules(9, prompt);
  assert.deepEqual(wires(), []);
  click('#hand-card-12');
  assert.deepEqual(wires(), []);
});

test('combat hover previews only a valid pair and leaves assigned wires intact', async (t) => {
  const { click, rules, move, wires, document, window } = await startWires(t);
  rules(8, ['Declare_attackers', { eligible_attackers: [22, 23], legal_defenders: [1] }]);
  move(null, '#p22');
  assert.ok(document.querySelector('.card-zoom'));
  assert.deepEqual(wires(), []);
  click('#p22');
  move('#p22', '#seat1');
  const attack = ['M150,507', '95,151', hot];
  assert.deepEqual(wires(), [attack]);
  click('#seat1');
  move('#seat1', null);
  assert.deepEqual(wires(), [attack]);
  click('#p23');
  move(null, '#seat1');
  assert.deepEqual(wires(), [attack, ['M750,507', '95,151', hot]]);
  move('#seat1', null);
  assert.deepEqual(wires(), [attack]);
  rules(9, ['Declare_blockers', { incoming_attackers: [101], eligible_blockers: [22, 23] }]);
  click('#p22');
  move(null, '#p23');
  assert.deepEqual(wires(), []);
  move('#p23', '#p101');
  assert.deepEqual(wires(), [['M150,507', '350,208', cool]]);
  act(() => {
    document.body.dispatchEvent(new window.KeyboardEvent('keydown', { key: 'Escape', bubbles: true }));
  });
  assert.deepEqual(wires(), []);
  click('#p101');
  move('#p101', '#p23');
  assert.deepEqual(wires(), [['M350,188', '750,499', cool]]);
  click('#p23');
  assert.deepEqual(wires(), [['M750,507', '350,208', cool]]);
});

test('changing focus lets the player target a permanent across the table before confirmation', async (t) => {
  const { rules, click, button, reply, sent, document } = await start(t);
  rules(8, priority([cast(8, ['Permanent', 101]), cast(9, ['Permanent', 102]), cast(10, ['Player', 3])]));
  click('#hand-card-12');
  assert.ok(button('#p101.eligible'));
  assert.ok(button('#seat3.eligible'));
  click('#seat2');
  click('#p102.eligible');
  assert.deepEqual(sent(), [
    ['Preview_payment', { seq: 1, decision_id: 8, payment: { index: 9, leave_open: [] } }],
  ]);
  reply(1, 8);
  assert.ok(button('#p102.victim'));
  assert.equal(document.querySelectorAll('#curve g').length, 1);
  click('#action .major');
  assert.deepEqual(sent()[1], [
    'Rules_action',
    { seq: 2, decision_id: 8, action: ['Choose_legal_index', { index: 9 }] },
  ]);
});

test('any-target spells keep a pin and can switch boards before targeting a player or permanent', async (t) => {
  const { rules, click, button, sent } = await start(t);
  rules(8, priority([
    cast(5, ['Permanent', 101]), cast(6, ['Player', 1]),
    cast(7, ['Permanent', 102]), cast(8, ['Player', 2]),
  ]));
  click('#seat2');
  click('#hand-card-12');
  assert.ok(button('#p102.eligible'));
  assert.match(button('#seat1').getAttribute('aria-label')!, /View battlefield/);
  click('#seat1');
  assert.ok(button('#p101.eligible'));
  assert.deepEqual(sent(), []);
  click('#p101');
  assert.deepEqual(sent()[0], [
    'Preview_payment', { seq: 1, decision_id: 8, payment: { index: 5, leave_open: [] } },
  ]);
  click('#middle .close');
  click('#hand-card-12');
  click('#seat2');
  assert.match(button('#seat2').getAttribute('aria-label')!, /Target player/);
  assert.equal(sent().length, 1);
  click('#seat2');
  assert.deepEqual(sent()[1], [
    'Preview_payment', { seq: 2, decision_id: 8, payment: { index: 8, leave_open: [] } },
  ]);
});

test('face-down cards stay backed while inspection follows the current viewer projection', async (t) => {
  const { view, rules, button, click, document, sent } = await start(t);
  const hidden = { ...obj(111, creature, 1), face_down: true, card: null, card_id: null };
  const mine = { ...obj(25, creature), face_down: true, card: { ...creature, name: 'Secret creature' } };
  const foretold: VisibleObject = {
    ...obj(26, instant), zone: ['Exile', 0], face_down: true, card: null,
    card_id: data.card_catalog![0].card_id,
  };
  const show = (permanent: VisibleObject) => view({
    players: seats.map((p) => p.seat === 0 ? { ...p, battlefield: [permanent], exile: [foretold] }
      : p.seat === 1 ? { ...p, battlefield: [hidden] } : p),
  });
  show(mine);
  rules(5, priority([cast(9, null, 26)]));
  assert.ok(button('#p25 .fallback'));
  assert.equal(button('#p25 .pt').textContent, '3/3');
  assert.doesNotMatch(button('#p25').textContent!, /Secret creature/);
  assert.doesNotMatch(button('#p111').getAttribute('aria-label')!, /Secret creature|Beast/);
  click('#p111');
  assert.equal(document.querySelector('dialog'), null);
  click('#p25');
  assert.equal(button('dialog').getAttribute('aria-label'), 'Secret creature');
  show({ ...mine, card: null, card_id: null });
  assert.equal(document.querySelector('dialog'), null);
  click('#p25');
  assert.equal(document.querySelector('dialog'), null);
  click('#myZones .tab');
  click('#myZones button.pile.ready');
  click('dialog .pile-option .item');
  assert.equal(button('dialog').getAttribute('aria-label'), data.card_catalog![0].card.name);
  click('dialog .commit');
  assert.ok(button('#middle #spell'));
  assert.deepEqual(sent()[0], [
    'Preview_payment', { seq: 1, decision_id: 5, payment: { index: 9, leave_open: [] } },
  ]);
});

test('select attackers and defenders, then assign two blockers in either order', async (t) => {
  const { rules, click, sent, button, document } = await start(t);
  rules(8, ['Declare_attackers', { eligible_attackers: [22, 23], legal_defenders: [1, 2, 3] }]);
  click('#p22');
  assert.ok(button('#action .major').disabled);
  click('#seat3');
  click('#p23');
  click('#seat1');
  assert.equal(document.querySelectorAll('#curve g').length, 2);
  click('#action .major');
  assert.deepEqual(sent()[0], [
    'Rules_action',
    {
      seq: 1,
      decision_id: 8,
      action: [
        'Declare_attackers',
        {
          assignments: [
            { attacker: 22, defender: 3 },
            { attacker: 23, defender: 1 },
          ],
        },
      ],
    },
  ]);
  rules(12, ['Declare_blockers', { incoming_attackers: [102], eligible_blockers: [22, 23] }]);
  click('#p102');
  click('#p22');
  click('#p23');
  click('#p102');
  assert.equal(document.querySelectorAll('#curve g').length, 2);
  click('#action .major');
  assert.deepEqual(sent()[1], [
    'Rules_action',
    {
      seq: 2,
      decision_id: 12,
      action: [
        'Declare_blockers',
        {
          assignments: [
            { blocker: 22, attacker: 102 },
            { blocker: 23, attacker: 102 },
          ],
        },
      ],
    },
  ]);
});

test('a private library top uses its own instance ID for review and disappears when visibility ends', async (t) => {
  const { rules, click, view, sent, document } = await start(t);
  view({ library_view: data.view.library_view, castable_ids: [77] });
  rules(8, priority([cast(5), cast(12, null, 77)]), {
    playable_card_ids: [12, 77],
    playable_library_top_id: 77,
  });
  click('#myZones .library-pile');
  click('.library-inspector .primary');
  assert.deepEqual(sent(), [
    ['Preview_payment', { seq: 1, decision_id: 8, payment: { index: 12, leave_open: [] } }],
  ]);
  view();
  rules(null, null);
  assert.equal(document.querySelector('.library-pile'), null);
  assert.equal(document.querySelector('.library-inspector'), null);
});

test('impact replay is local, skippable, optional, and yields to a live decision', async (t) => {
  const { view, rules, click, button, document, sent } = await start(t);
  const hit = (id: number) =>
    view({ stack: [{ ...data.view.stack[0], id, controller: 1, targets: [['Object', 22]] }] });
  rules(null, null);
  hit(37);
  view();
  assert.ok(button('#arena[data-step=impact]'));
  assert.ok(button('#p22.victim'));
  click('#action .major');
  assert.equal(document.querySelector('#tempo'), null);
  hit(38);
  view();
  rules(16, priority([cast(9)]));
  assert.equal(document.querySelector('#tempo'), null);
  assert.equal(button('#action .major').textContent, 'Pass');
  rules(null, null);
  click('button[aria-label="Three-second impact pause"]');
  hit(39);
  view();
  assert.equal(document.querySelector('#tempo'), null);
  assert.deepEqual(sent(), []);
});

test('a conflicting hold can only be released by a separate confirmation, and cancel preserves it', async (t) => {
  const { window, socket, document, button, click, sent, reply } = await start(t);
  const fail = (seq: number) =>
    act(() =>
      socket.receive([
        'Error',
        { seq, message: 'Cannot pay mana cost while satisfying leave_open constraint' },
      ]),
    );
  act(() => {
    button('#hand-card-11').dispatchEvent(new window.MouseEvent('contextmenu', { bubbles: true }));
  });
  click('#hand-card-12');
  fail(1);
  assert.ok(button('#action .major').disabled);
  assert.deepEqual(sent()[1], [
    'Preview_payment',
    { seq: 2, decision_id: 4, payment: { index: 3, leave_open: [] } },
  ]);
  reply(2, 4);
  assert.equal(button('#action .major').textContent, 'Release & cast');
  assert.match(button('#middle').textContent!, /Releases Counterspell/);
  assert.equal(document.querySelector('#alt'), null);
  click('#p21');
  assert.equal(sent().length, 2);
  click('dialog .close');
  click('#middle .close');
  assert.ok(button('#hand-card-11.reserved'));
  click('#hand-card-12');
  fail(3);
  reply(4, 4);
  assert.ok(sent().every((m) => m[0] === 'Preview_payment'));
  click('#action .major');
  assert.equal(document.querySelector('#hand .reserved'), null);
  assert.deepEqual(sent().at(-1), [
    'Rules_action',
    { seq: 5, decision_id: 4, action: ['Choose_legal_index', { index: 3 }] },
  ]);
});

test('an activation shows its cost without offering mana swaps or discarding a hold', async (t) => {
  const { window, socket, document, button, click, rules, sent, reply } = await start(t);
  rules(5, priority([cast(2, null, 22)]));
  act(() => {
    button('#hand-card-11').dispatchEvent(new window.MouseEvent('contextmenu', { bubbles: true }));
  });
  click('#p22');
  act(() => socket.receive(['Error', { seq: 1, message: 'Mana holds are unavailable for activated abilities' }]));
  assert.deepEqual(sent()[1], [
    'Preview_payment', { seq: 2, decision_id: 5, payment: { index: 2, leave_open: [] } },
  ]);
  reply(2, 5, { is_activation: true, tapped: [22] });
  assert.equal(button('#action .major').textContent, 'Activate');
  assert.match(button('#middle').textContent!, /Mana holds do not apply/);
  assert.doesNotMatch(button('#middle').textContent!, /conflict|Releases/);
  assert.equal(document.querySelector('#alt, #middle [title="Adjust payment"]'), null);
  click('#p22');
  assert.equal(sent().length, 2);
  click('dialog .close');
  click('#action .major');
  assert.deepEqual(sent()[2], [
    'Rules_action', { seq: 3, decision_id: 5, action: ['Choose_legal_index', { index: 2 }] },
  ]);
  rules(6, priority([cast(3)]));
  assert.ok(button('#hand-card-11.reserved'));
  click('#hand-card-12');
  assert.deepEqual(sent()[3], [
    'Preview_payment', { seq: 4, decision_id: 6, payment: { index: 3, leave_open: [['U'], ['U']] } },
  ]);
});

test('adjusting a payment invalidates the original estimate and commits only the reviewed colors', async (t) => {
  const { button, click, sent, reply } = await start(t);
  click('#hand-card-12');
  reply(1, 4);
  click('#alt');
  click('button[aria-label="Keep one more red"]');
  assert.ok(button('#action .major').disabled);
  assert.deepEqual(sent()[1], [
    'Preview_payment',
    { seq: 2, decision_id: 4, payment: { index: 3, leave_open: [['R']] } },
  ]);
  reply(2, 4);
  click('dialog .commit');
  click('#action .major');
  assert.deepEqual(sent()[2], [
    'Rules_action',
    { seq: 3, decision_id: 4, action: ['Choose_with_mana', { index: 3, leave_open: [['R']] }] },
  ]);
});

test('a spell on the stack is a physical target, with the wire retained on review', async (t) => {
  const { view, rules, button, click, reply, sent, document, move, wires } = await startWires(t);
  const top = { ...data.view.stack[0], card: instant, card_id: null, id: 58, controller: 1, targets: [] };
  view({ stack: [top] });
  rules(6, priority([cast(4, ['Stack_item', 58])]));
  click('#hand-card-12');
  move(null, '#stack-card-58');
  assert.deepEqual(wires(), [['M482,312', '850,201', cool]]);
  // An anchor with the same ID outside this board cannot prolong a pointer preview.
  const other = document.createElement('button');
  other.id = 'stack-card-58';
  document.body.append(other);
  view();
  assert.deepEqual(wires(), []);
  other.remove();
  view({ stack: [top] });
  assert.deepEqual(wires(), []);
  move(null, '#stack-card-58');
  click('#opField #stack-card-58.eligible');
  assert.deepEqual(sent(), [
    ['Preview_payment', { seq: 1, decision_id: 6, payment: { index: 4, leave_open: [] } }],
  ]);
  reply(1, 6);
  assert.ok(button('#stack-card-58.victim'));
  assert.deepEqual(wires(), [['M482,312', '850,201', hot]]);
  click('#stack-card-58');
  assert.ok(button('dialog .arena-inspect'));
  view();
  assert.equal(document.querySelector('dialog'), null);
  assert.deepEqual(wires(), [['M482,312', '950,201', hot]]);
});

test('all plays and each card keep prompt order across modes and untargeted choices', async (t) => {
  const { rules, click, document, button, sent } = await start(t);
  rules(8, priority([
    cast(18, ['Permanent', 101], 12, 'First mode'),
    {
      index: 4,
      kind: ['Special_action', { card_id: 11, card_name: 'Counterspell', action: ['Foretell'], cost: '2' }],
      description: 'Foretell Counterspell',
    },
    { index: 5, kind: ['Pass'], description: 'Pass' },
    cast(7),
    cast(2, ['Permanent', 23], 12, 'Second mode'),
    cast(0, ['Permanent', 22], 12, 'First mode'),
    { index: 21, kind: ['Play_land', { card_id: 12, card_name: 'Land face' }], description: 'Play land' },
  ]));
  const names = () => Array.from(document.querySelectorAll('dialog .item strong'), (el) => el.textContent);
  click('#alt');
  assert.deepEqual(names(), ['First mode', 'Counterspell', 'Ponder', 'Second mode', 'Land face']);
  click('dialog .close');
  assert.ok(button('#hand-card-11.canCast'));
  click('#hand-card-12.canCast');
  assert.deepEqual(names(), ['First mode', 'Ponder', 'Second mode', 'Land face']);
  click('dialog .item:first-child');
  assert.ok(button('#p101.eligible'));
  assert.ok(button('#p22.eligible'));
  assert.equal(document.querySelector('#p23.eligible'), null);
  click('#middle .close');
  click('#hand-card-12');
  click('dialog .item:nth-child(2)');
  click('#middle .close');
  click('#hand-card-12');
  click('dialog .item:last-child');
  assert.deepEqual(sent(), [
    ['Preview_payment', { seq: 1, decision_id: 8, payment: { index: 7, leave_open: [] } }],
    ['Rules_action', { seq: 2, decision_id: 8, action: ['Choose_legal_index', { index: 21 }] }],
  ]);
});

test('targeting distinguishes a player, permanent and stack item with the same ID', async (t) => {
  const { view, rules, click, document, sent } = await start(t);
  view({
    players: seats.map((p) => p.seat === 1 ? { ...p, battlefield: [obj(1, creature, 1)] } : p),
    stack: [{ ...data.view.stack[0], card: instant, card_id: null, id: 1, controller: 1, targets: [] }],
  });
  rules(8, priority([cast(13, ['Player', 1]), cast(2, ['Permanent', 1]), cast(6, ['Stack_item', 1])]));
  click('#hand-card-12');
  click('#p1.eligible');
  rules(9, priority([cast(17, ['Stack_item', 1])]));
  click('#hand-card-12');
  assert.equal(document.querySelector('#p1.eligible, #seat1.eligible'), null);
  click('#stack-card-1.eligible');
  assert.deepEqual(sent(), [
    ['Preview_payment', { seq: 1, decision_id: 8, payment: { index: 2, leave_open: [] } }],
    ['Preview_payment', { seq: 2, decision_id: 9, payment: { index: 17, leave_open: [] } }],
  ]);
});

test('repeated prompts keep targeting, new decisions and missing prompts clear it', async (t) => {
  const { rules, click, document, button, sent } = await start(t);
  const prompt = priority([cast(9, ['Permanent', 101])]);
  rules(8, prompt);
  click('#hand-card-12');
  rules(8, prompt);
  assert.ok(button('#p101.eligible'));
  rules(9, prompt);
  assert.equal(document.querySelector('#p101.eligible, #spell'), null);
  rules(9, priority([cast(3, ['Player', 0], 11)]));
  assert.equal(document.querySelector('#hand-card-12.canCast'), null);
  click('#hand-card-11.canCast');
  assert.ok(button('#seat0.eligible'));
  rules(null, null);
  assert.equal(document.querySelector('#arena .eligible, #arena .canCast, #spell, #alt'), null);
  assert.deepEqual(sent(), []);
});

test('several plays on the same target keep their own descriptions and indexes', async (t) => {
  const { rules, click, button, sent } = await start(t);
  rules(
    8,
    priority([
      { ...cast(6, ['Permanent', 101]), description: 'Pay alternate cost' },
      { ...cast(12, ['Permanent', 101]), description: 'Pay mana' },
    ]),
  );
  click('#hand-card-12');
  click('#action .major');
  assert.match(button('dialog .item:first-child').textContent!, /Pay alternate cost/);
  assert.match(button('dialog .item:last-child').textContent!, /Pay mana/);
  click('dialog .close');
  click('#p101');
  assert.match(button('dialog').textContent!, /Pay alternate cost/);
  assert.match(button('dialog').textContent!, /Pay mana/);
  click('dialog .item:last-child');
  assert.deepEqual(sent(), [
    ['Preview_payment', { seq: 1, decision_id: 8, payment: { index: 12, leave_open: [] } }],
  ]);
});

test('a three second impact expires without submitting a move or replaying an answered spell', async (t) => {
  const { window, view, rules, button, document, sent } = await start(t);
  const timers = t.mock.method(window, 'setTimeout');
  const hit = (id: number) =>
    view({ stack: [{ ...data.view.stack[0], id, controller: 1, targets: [['Player', 0]] }] });
  hit(12);
  rules(null, null);
  view();
  assert.equal(document.querySelector('#tempo'), null);
  hit(13);
  view();
  assert.ok(button('#arena[data-step=impact]'));
  const timeout = timers.mock.calls.find((c) => c.arguments[1] === 3000);
  assert.ok(timeout);
  const expire = timeout.arguments[0];
  assert.equal(typeof expire, 'function');
  act(() => {
    if (typeof expire === 'function') expire();
  });
  assert.equal(document.querySelector('#tempo'), null);
  assert.deepEqual(sent(), []);
});

test('the game result leaves the board inspectable without duplicate winner alerts', async (t) => {
  const { view, rules, click, button, document, sent } = await start(t);
  const reason = 'Bea wins!';
  rules(null, null, { phase: ['Finished', { winner: 1, reason }] });
  view({ alerts: [reason] });
  assert.equal(document.querySelector('.alert-banner'), null);
  assert.match(button('.game-over-banner').textContent!, /Bea wins the pod/);
  assert.equal(document.querySelector('#action'), null);
  click('.game-over-actions button:last-child');
  assert.ok(button('.game-over-mini-bar'));
  click('#seat2');
  assert.ok(button('#p102'));
  assert.deepEqual(sent(), []);
});

test('a pending payment cannot follow a player into a spectator session', async (t) => {
  const { window, socket, sockets, click, sent, button, document, reply } = await start(t);
  click('#hand-card-12');
  assert.equal(sent()[0][0], 'Preview_payment');
  const clock = t.mock.method(window, 'setTimeout');
  act(() => socket.close());
  reply(1, 4);
  assert.equal(document.querySelector('#arena'), null);
  const reconnect = clock.mock.calls.find((c) => c.arguments[1] === 1500)?.arguments[0];
  assert.ok(typeof reconnect === 'function');
  act(() => { reconnect(); });
  const spectator = sockets[1];
  act(() => {
    spectator.onopen?.();
    spectator.receive(['Welcome', { room: 'pod-42', viewer: ['Spectator'], token: null, max_seats: 4 }]);
    spectator.receive(['View', {
      ...data,
      view: { ...game, viewer: ['Spectator'], players: seats.map((p) => ({ ...p, hand: [] })) },
    }]);
    spectator.receive(['Rules_state', {
      ...active, pending_prompt: null, decision_id: null, playable_card_ids: [],
    }]);
  });
  reply(1, 4);
  assert.equal(button('#action .major').textContent, 'Spectating');
  assert.equal(document.querySelector('#hand, .reserved, #middle .review'), null);
  assert.equal(sent().length, 1);
});

test('choosing a target from the list follows its controller even after pinning another board', async (t) => {
  const { rules, click, button, reply, sent } = await start(t);
  rules(8, priority([cast(8, ['Permanent', 101]), cast(9, ['Permanent', 102]), cast(10, ['Player', 2])]));
  click('#hand-card-12');
  click('#seat3');
  assert.ok(button('#p103'));
  click('#action .major');
  click('dialog .item:nth-child(2)');
  reply(1, 8);
  assert.deepEqual(sent(), [
    ['Preview_payment', { seq: 1, decision_id: 8, payment: { index: 9, leave_open: [] } }],
  ]);
  assert.ok(button('#p102.victim'));
});

test('an inspection stays closed when a card leaves view and later reappears', async (t) => {
  const { window, view, button, document, click, sent } = await start(t);
  click('#p101');
  assert.ok(button('dialog'));
  view({ players: seats.map((p) => p.seat === 1 ? { ...p, battlefield: [] } : p) });
  assert.equal(document.querySelector('dialog'), null);
  view();
  assert.equal(document.querySelector('dialog'), null);
  act(() => {
    document.body.dispatchEvent(new window.KeyboardEvent('keydown', { key: ' ', bubbles: true }));
  });
  assert.equal(sent().at(-1)?.[0], 'Rules_action');
});
