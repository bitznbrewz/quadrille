import assert from 'node:assert/strict';
import { test, type TestContext } from 'node:test';
import { act } from 'react';
import type { ClientMsg, RulesLegalChoice, RulesStateView, TableView } from '../protocol';
import { mountTable } from './mountTable';
import { OCAML_SERVER_MSG_FIXTURES } from './ocaml_wire_fixtures.generated';

const views = OCAML_SERVER_MSG_FIXTURES.filter(m => m[0] === 'View').map(m => m[1]);
const owner = views.find(v => v.view.viewer[0] === 'Seat')!;
const spectator = views.find(v => v.view.viewer[0] === 'Spectator')!;
const active = OCAML_SERVER_MSG_FIXTURES.find(m => m[0] === 'Rules_state')![1];
const top = owner.view.library_view!.cards[0].card;
const topId = active.playable_library_top_id!;
const handId = owner.view.players[0].hand[0].id;
const land = (id: number, index: number): RulesLegalChoice => ({
  index, kind: ['Play_land', { card_id: id, card_name: top.name + ' [Land]' }],
  description: 'Play land Bala Ged Sanctuary',
});
const spell = (target: boolean): RulesLegalChoice => ({
  index: 7,
  kind: ['Cast_spell', {
    card_id: topId, card_name: 'Bala Ged Recovery [Top]', from_command_zone: false,
    effective_mana_value: 3, target: target ? ['Player', 1] : null,
  }],
  description: 'Cast Bala Ged Recovery',
});

const self = '.player-area.is-self .library-pile';
const opponent = '.player-area:not(.is-self) .library-pile';
const inspector = '.library-inspector[open]';

async function start(t: TestContext) {
  const { sockets, window, document, cleanup } = await mountTable('classic');
  t.after(cleanup);
  const socket = sockets[0];
  const resize = (width: number, height: number) => act(() => {
    Object.assign(window, { innerWidth: width, innerHeight: height });
    window.dispatchEvent(new window.Event('resize'));
  });
  const view = (update: Partial<TableView>) => act(() => {
    socket.receive(['View', { ...owner, view: { ...owner.view, ...update } }]);
  });
  const rules = (update: Partial<RulesStateView>) => act(() => {
    socket.receive(['Rules_state', { ...active, mulligan_status: [], ...update }]);
  });
  const priority = (choices: RulesLegalChoice[], id: number | null = topId) => rules({
    playable_library_top_id: id, playable_card_ids: id === null ? [handId] : [id, handId],
    pending_prompt: ['Priority', { choices: [land(handId, 1), ...choices] }],
  });
  const button = (selector: string) => {
    const el = document.querySelector<HTMLButtonElement>(selector);
    assert.ok(el, 'Missing ' + selector);
    return el;
  };
  const click = (selector: string) => act(() => button(selector).click());
  const pointer = (selector: string, type: string, pointerType: 'mouse' | 'touch') => act(() => {
    button(selector).dispatchEvent(new window.PointerEvent(type, { bubbles: true, pointerType }));
  });
  const sent = () => socket.sent.map(s => JSON.parse(s) as ClientMsg).filter(m => m[0] !== 'Hello');
  resize(1440, 900);
  act(() => {
    socket.onopen?.();
    socket.receive(['Welcome', { room: 'pod-42', viewer: ['Seat', 0], token: 'tok_abc123', max_seats: 4 }]);
    socket.receive(['View', owner]);
  });
  assert.doesNotMatch(document.body.textContent!, /Shuffle & Close/);
  priority([land(topId, 5)]);
  return { socket, window, document, resize, view, rules, priority, button, click, pointer, sent };
}

test('face-up desktop pile previews, pins both faces and plays the top land by ID exactly once', async t => {
  const { document, button, click, pointer, sent, priority } = await start(t);
  const pile = button(self);
  assert.ok(pile.matches('.zone-pile.is-rules-playable'));
  assert.equal(pile.querySelector('img')?.src, top.faces[0].image_uri_small);
  assert.equal(pile.querySelector('.zone-pile-count')?.textContent, '85');
  assert.equal(pile.querySelector('.cmd-cast-pill')?.textContent, 'PLAY');
  pointer(self, 'pointerover', 'mouse');
  assert.equal(document.querySelector('.card-zoom img')?.getAttribute('alt'), top.faces[0].name);
  click(self);
  pointer(self, 'pointerout', 'mouse');
  assert.equal(document.querySelector('.card-zoom'), null);
  assert.match(button(inspector).textContent!, /Only you can see/);
  assert.equal(document.querySelector('.library-play-description')?.textContent, 'Play land Bala Ged Sanctuary');
  click(inspector + ' .modal-footer button');
  assert.equal(document.querySelector(inspector + ' img')?.getAttribute('src'), top.faces[1].image_uri_large);
  assert.match(button(inspector).textContent!, /enters tapped/);
  assert.deepEqual(sent(), []);
  assert.equal(button(inspector + ' .primary').textContent, 'Play land');
  click(inspector + ' .primary');
  assert.equal(document.querySelector(inspector), null);
  priority([land(topId, 5)]); // an unrelated update repeats the submitted decision
  assert.ok(!button(self).classList.contains('is-rules-playable'));
  assert.equal(sent().length, 1);
  assert.deepEqual(sent()[0], ['Rules_action', {
    seq: 1, decision_id: active.decision_id, action: ['Choose_legal_index', { index: 5 }],
  }]);
});

test('compact phone and foldable show art, preserve touch inspection and cast from the library', async t => {
  const { document, resize, button, click, pointer, priority, sent } = await start(t);
  priority([spell(false)]);
  for (const [width, height] of [[375, 812], [800, 530]]) {
    resize(width, height);
    const pile = button(self);
    assert.ok(pile.matches('.zone-chip-btn.is-rules-playable'));
    assert.equal(pile.querySelector('img')?.src, top.faces[0].art_crop_uri);
    assert.equal(pile.querySelector('.zone-pile-count')?.textContent, '85');
    assert.equal(pile.querySelector('.cmd-cast-pill')?.textContent, 'PLAY');
    assert.equal(button(opponent).querySelector('img')?.alt, 'Sol Ring');
    pointer(self, 'pointerover', 'touch');
    assert.equal(document.querySelector('.card-zoom'), null);
    click(self);
    pointer(self, 'pointerout', 'touch');
    assert.equal(button(inspector + ' .primary').textContent, 'Cast spell');
    if (width === 375) click(inspector + ' .modal-header button');
  }
  assert.deepEqual(sent(), []);
  click(inspector + ' .primary');
  assert.deepEqual(sent().map(m => m[0] === 'Rules_action' && m[1].action),
    [['Choose_legal_index', { index: 7 }]]);
});

test('a look alone never plays a hand duplicate, and losing visibility clears pinned and hover previews', async t => {
  const { document, button, click, pointer, view, rules, priority, sent } = await start(t);
  priority([], null);
  assert.equal(button(self).querySelector('.cmd-cast-pill'), null);
  click(self);
  assert.equal(button(inspector).querySelector('.primary'), null);
  view({ library_view: null });
  assert.equal(document.querySelector(self + ', ' + inspector), null);
  view({ library_view: owner.view.library_view });
  pointer(self, 'pointerover', 'mouse');
  assert.ok(document.querySelector('.card-zoom'));
  view({ library_view: null });
  assert.equal(document.querySelector('.card-zoom'), null);
  view({ library_view: owner.view.library_view });
  rules({ pending_prompt: ['Choose_options', {
    header: 'Order the top three', min_choices: 1, max_choices: 1, options: ['Keep order'],
  }], playable_library_top_id: null, playable_card_ids: [] });
  click('.rules-choice-modal .library-pile');
  assert.match(button(inspector).textContent!, /Bala Ged Recovery/);
  assert.equal(button(inspector).querySelector('.primary'), null);
  assert.deepEqual(sent(), []);
});

test('multiple legal plays open the usual picker and require an explicit selection', async t => {
  const { button, click, priority, sent, document } = await start(t);
  priority([land(topId, 5), spell(true)]);
  click(self);
  assert.equal(button(inspector + ' .primary').textContent, 'Choose play');
  click(inspector + ' .primary');
  assert.equal(document.querySelectorAll('.target-choice-btn').length, 2);
  assert.ok(button('.target-confirm-btn').disabled);
  click('.target-choice-btn:last-child');
  assert.deepEqual(sent(), []);
  click('.target-confirm-btn');
  assert.deepEqual(sent().map(m => m[0] === 'Rules_action' && m[1].action),
    [['Choose_legal_index', { index: 7 }]]);
});

test('opponents and reconnecting spectators can inspect public cards, with no private top or play action', async t => {
  const { socket, document, window, button, click, rules, sent } = await start(t);
  const checkPublic = () => {
    assert.equal(button(opponent).querySelector('img')?.alt, 'Sol Ring');
    assert.equal(button(opponent).querySelector('.cmd-cast-pill'), null);
    click(opponent);
    assert.match(button(inspector).textContent!, /Revealed to everyone/);
    assert.equal(button(inspector).querySelector('.primary'), null);
    act(() => {
      button(inspector).dispatchEvent(new window.KeyboardEvent('keydown', { key: 'Escape', bubbles: true }));
    });
    assert.equal(document.querySelector(inspector), null);
  };
  checkPublic();
  click(self);
  act(() => {
    socket.receive(['Welcome', { room: 'pod-42', viewer: ['Spectator'], token: null, max_seats: 4 }]);
    socket.receive(['View', spectator]);
  });
  rules({ pending_prompt: null, playable_card_ids: [], playable_library_top_id: null, decision_id: null });
  assert.equal(document.querySelector(inspector + ', ' + self), null);
  assert.equal(document.querySelectorAll('.library-pile').length, 1);
  checkPublic();
  assert.deepEqual(sent(), []);
});

test('art failures keep the name and rules text available, and a new top closes the old card', async t => {
  const { document, window, click, button, view } = await start(t);
  act(() => { button(self).querySelector('img')!.dispatchEvent(new window.Event('error')); });
  assert.equal(button(self).querySelector('.library-top-fallback')?.textContent, top.name);
  click(self);
  act(() => { button(inspector).querySelector('img')!.dispatchEvent(new window.Event('error')); });
  assert.match(button(inspector).textContent!, /Return target card/);
  const card = owner.view.players[1].revealed_library_top!;
  view({ library_view: { ...owner.view.library_view!, cards: [{ index: 0, card }] }, castable_ids: [handId] });
  assert.equal(document.querySelector(inspector), null);
  assert.equal(button(self).querySelector('img')?.alt, card.name);
  assert.equal(button(self).querySelector('.cmd-cast-pill'), null);
});

test('hidden rules piles cannot draw and manual tables retain desktop draw and phone menus', async t => {
  const { document, click, view, rules, resize, sent } = await start(t);
  view({ library_view: null });
  click('.is-self .zone-piles .zone-pile:first-child');
  assert.deepEqual(sent(), []);
  rules({ mode: ['Manual'], pending_prompt: null, decision_id: null, playable_card_ids: [] });
  assert.equal(document.querySelector('.library-pile'), null);
  const manualPile = '.is-self [data-drop-zone="library:0"]';
  resize(375, 812);
  click(manualPile);
  assert.match(document.querySelector('.ctx-menu')?.textContent ?? '', /Draw 1/);
  assert.deepEqual(sent(), []);
  resize(1440, 900);
  click(manualPile);
  assert.deepEqual(sent().map(m => m[0] === 'Command' && m[1].command), [['Draw', { seat: 0, count: 1 }]]);
});
