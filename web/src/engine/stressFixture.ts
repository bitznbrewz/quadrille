import {
  ALL_STEPS,
  Arrow,
  CardCatalogEntry,
  CardRef,
  Command,
  PlayerView,
  Position,
  Seat,
  ServerViewPayload,
  StepName,
  TableEvent,
  TableView,
  VisibleLogEntry,
  VisibleObject,
  VisibleStackItem,
} from '../protocol';

interface TemplateCard {
  name: string;
  mana_cost: string;
  type_line: string;
  oracle_text: string;
  power: string | null;
  toughness: string | null;
  loyalty: string | null;
  cmc: number;
  is_land: boolean;
  is_token?: boolean;
  palette: [string, string, string];
  glyph: string;
}

const CARD_TEMPLATES: TemplateCard[] = [
  {
    name: 'Zedruu the Greathearted',
    mana_cost: '{1}{U}{R}{W}',
    type_line: 'Legendary Creature — Minotaur Monk',
    oracle_text: 'At the beginning of your upkeep, you gain X life and draw X cards, where X is the number of permanents you own that your opponents control.',
    power: '2',
    toughness: '4',
    loyalty: null,
    cmc: 4,
    is_land: false,
    palette: ['#1d4f7c', '#6c4928', '#8d2d25'],
    glyph: '⚖',
  },
  {
    name: 'Liesa, Shroud of Dusk',
    mana_cost: '{2}{W}{W}{B}',
    type_line: 'Legendary Creature — Angel',
    oracle_text: 'Flying, lifelink. Whenever a player casts a spell, they lose 2 life.',
    power: '5',
    toughness: '5',
    loyalty: null,
    cmc: 5,
    is_land: false,
    palette: ['#3d2b4f', '#1c1829', '#5a4528'],
    glyph: '☽',
  },
  {
    name: 'Ghyrson Starn, Kelermorph',
    mana_cost: '{1}{U}{R}',
    type_line: 'Legendary Creature — Tyranid Human',
    oracle_text: 'Ward {2}. Whenever another source you control deals exactly 1 damage to a permanent or player, Ghyrson Starn deals 2 damage to that permanent or player.',
    power: '3',
    toughness: '2',
    loyalty: null,
    cmc: 3,
    is_land: false,
    palette: ['#164b7a', '#1b1d33', '#96271d'],
    glyph: '✦',
  },
  {
    name: 'Atraxa, Praetors\' Voice',
    mana_cost: '{G}{W}{U}{B}',
    type_line: 'Legendary Creature — Phyrexian Angel Horror',
    oracle_text: 'Flying, vigilance, deathtouch, lifelink. At the beginning of your end step, proliferate.',
    power: '4',
    toughness: '4',
    loyalty: null,
    cmc: 4,
    is_land: false,
    palette: ['#173d36', '#2c2246', '#4a3d22'],
    glyph: '✧',
  },
  {
    name: 'Krenko, Mob Boss',
    mana_cost: '{2}{R}{R}',
    type_line: 'Legendary Creature — Goblin Warrior',
    oracle_text: '{T}: Create X 1/1 red Goblin creature tokens, where X is the number of Goblins you control.',
    power: '3',
    toughness: '3',
    loyalty: null,
    cmc: 4,
    is_land: false,
    palette: ['#6d2118', '#33110e', '#99421c'],
    glyph: '⚔',
  },
  {
    name: 'Golbez, Crystal Collector',
    mana_cost: '{2}{U}{B}',
    type_line: 'Legendary Creature — Human Wizard',
    oracle_text: 'At the beginning of your end step, surveil X where X is the number of artifacts you control.',
    power: '3',
    toughness: '4',
    loyalty: null,
    cmc: 4,
    is_land: false,
    palette: ['#19214f', '#120f26', '#401b56'],
    glyph: '◈',
  },
  {
    name: 'Tezzeret, Master of the Bridge',
    mana_cost: '{4}{U}{B}',
    type_line: 'Legendary Planeswalker — Tezzeret',
    oracle_text: '+2: Tezzeret deals X damage to each opponent, where X is the number of artifacts you control. You gain X life.',
    power: null,
    toughness: null,
    loyalty: '5',
    cmc: 6,
    is_land: false,
    palette: ['#154a64', '#262f66', '#110f24'],
    glyph: '◎',
  },
  {
    name: 'Niv-Mizzet, Parun',
    mana_cost: '{U}{U}{U}{R}{R}{R}',
    type_line: 'Legendary Creature — Dragon Wizard',
    oracle_text: 'Flying. Whenever you draw a card, Niv-Mizzet deals 1 damage to any target.',
    power: '5',
    toughness: '5',
    loyalty: null,
    cmc: 6,
    is_land: false,
    palette: ['#123d7a', '#2c1d4c', '#9c2920'],
    glyph: '❖',
  },
  {
    name: 'Esper Sentinel',
    mana_cost: '{W}',
    type_line: 'Artifact Creature — Human Soldier',
    oracle_text: 'Whenever an opponent casts their first noncreature spell each turn, draw a card unless that player pays {X}.',
    power: '1',
    toughness: '1',
    loyalty: null,
    cmc: 1,
    is_land: false,
    palette: ['#4d4635', '#2a261e', '#6d6248'],
    glyph: '🛡',
  },
  {
    name: 'Rhystic Study',
    mana_cost: '{2}{U}',
    type_line: 'Enchantment',
    oracle_text: 'Whenever an opponent casts a spell, you may draw a card unless that player pays {1}.',
    power: null,
    toughness: null,
    loyalty: null,
    cmc: 3,
    is_land: false,
    palette: ['#18426e', '#102542', '#2f6ea6'],
    glyph: '✧',
  },
  {
    name: 'Smothering Tithe',
    mana_cost: '{3}{W}',
    type_line: 'Enchantment',
    oracle_text: 'Whenever an opponent draws a card, that player may pay {2}. If the player doesn\'t, you create a Treasure token.',
    power: null,
    toughness: null,
    loyalty: null,
    cmc: 4,
    is_land: false,
    palette: ['#6e521d', '#33240d', '#9e772b'],
    glyph: '♛',
  },
  {
    name: 'Propaganda',
    mana_cost: '{2}{U}',
    type_line: 'Enchantment',
    oracle_text: 'Creatures can\'t attack you unless their controller pays {2} for each creature they control that\'s attacking you.',
    power: null,
    toughness: null,
    loyalty: null,
    cmc: 3,
    is_land: false,
    palette: ['#1b4875', '#10243d', '#367cb8'],
    glyph: '◉',
  },
  {
    name: 'Lightning Greaves',
    mana_cost: '{2}',
    type_line: 'Artifact — Equipment',
    oracle_text: 'Equipped creature has haste and shroud. Equip {0}.',
    power: null,
    toughness: null,
    loyalty: null,
    cmc: 2,
    is_land: false,
    palette: ['#323b47', '#1a2029', '#5b6b80'],
    glyph: '⚡',
  },
  {
    name: 'Sol Ring',
    mana_cost: '{1}',
    type_line: 'Artifact',
    oracle_text: '{T}: Add {C}{C}.',
    power: null,
    toughness: null,
    loyalty: null,
    cmc: 1,
    is_land: false,
    palette: ['#262938', '#11131d', '#9c6c20'],
    glyph: '◯',
  },
  {
    name: 'Arcane Signet',
    mana_cost: '{2}',
    type_line: 'Artifact',
    oracle_text: '{T}: Add one mana of any color in your commander\'s color identity.',
    power: null,
    toughness: null,
    loyalty: null,
    cmc: 2,
    is_land: false,
    palette: ['#2c3c4f', '#141c26', '#7a6230'],
    glyph: '◇',
  },
  {
    name: 'Treasure',
    mana_cost: '',
    type_line: 'Token Artifact — Treasure',
    oracle_text: '{T}, Sacrifice this artifact: Add one mana of any color.',
    power: null,
    toughness: null,
    loyalty: null,
    cmc: 0,
    is_land: false,
    is_token: true,
    palette: ['#694c19', '#2b1e0b', '#9e6c1e'],
    glyph: '◆',
  },
  {
    name: 'Soldier',
    mana_cost: '',
    type_line: 'Token Creature — Soldier',
    oracle_text: 'Vigilance',
    power: '1',
    toughness: '1',
    loyalty: null,
    cmc: 0,
    is_land: false,
    is_token: true,
    palette: ['#574e38', '#29241a', '#857857'],
    glyph: '⚑',
  },
  {
    name: 'Goblin',
    mana_cost: '',
    type_line: 'Token Creature — Goblin',
    oracle_text: 'Haste',
    power: '1',
    toughness: '1',
    loyalty: null,
    cmc: 0,
    is_land: false,
    is_token: true,
    palette: ['#6e261c', '#2e100c', '#9e3824'],
    glyph: '▲',
  },
  {
    name: 'Command Tower',
    mana_cost: '',
    type_line: 'Land',
    oracle_text: '{T}: Add one mana of any color in your commander\'s color identity.',
    power: null,
    toughness: null,
    loyalty: null,
    cmc: 0,
    is_land: true,
    palette: ['#32394a', '#161b26', '#695735'],
    glyph: '♖',
  },
  {
    name: 'Island',
    mana_cost: '',
    type_line: 'Basic Land — Island',
    oracle_text: '({T}: Add {U}.)',
    power: null,
    toughness: null,
    loyalty: null,
    cmc: 0,
    is_land: true,
    palette: ['#184266', '#0d243b', '#26688f'],
    glyph: '💧',
  },
  {
    name: 'Plains',
    mana_cost: '',
    type_line: 'Basic Land — Plains',
    oracle_text: '({T}: Add {W}.)',
    power: null,
    toughness: null,
    loyalty: null,
    cmc: 0,
    is_land: true,
    palette: ['#695f44', '#2e291d', '#998b63'],
    glyph: '☀',
  },
  {
    name: 'Mountain',
    mana_cost: '',
    type_line: 'Basic Land — Mountain',
    oracle_text: '({T}: Add {R}.)',
    power: null,
    toughness: null,
    loyalty: null,
    cmc: 0,
    is_land: true,
    palette: ['#69281d', '#2b110d', '#943c26'],
    glyph: '⛰',
  },
  {
    name: 'Swamp',
    mana_cost: '',
    type_line: 'Basic Land — Swamp',
    oracle_text: '({T}: Add {B}.)',
    power: null,
    toughness: null,
    loyalty: null,
    cmc: 0,
    is_land: true,
    palette: ['#352445', '#171021', '#543b6b'],
    glyph: '☾',
  },
  {
    name: 'Forest',
    mana_cost: '',
    type_line: 'Basic Land — Forest',
    oracle_text: '({T}: Add {G}.)',
    power: null,
    toughness: null,
    loyalty: null,
    cmc: 0,
    is_land: true,
    palette: ['#1a4a2e', '#0d2618', '#2c7046'],
    glyph: '🌲',
  },
  {
    name: 'Counterspell',
    mana_cost: '{U}{U}',
    type_line: 'Instant',
    oracle_text: 'Counter target spell.',
    power: null,
    toughness: null,
    loyalty: null,
    cmc: 2,
    is_land: false,
    palette: ['#144c8a', '#0a1c38', '#44c2ff'],
    glyph: '✕',
  },
  {
    name: 'Swords to Plowshares',
    mana_cost: '{W}',
    type_line: 'Instant',
    oracle_text: 'Exile target creature. Its controller gains life equal to its power.',
    power: null,
    toughness: null,
    loyalty: null,
    cmc: 1,
    is_land: false,
    palette: ['#806a3c', '#2c271b', '#c9ae6b'],
    glyph: '⚔',
  },
  {
    name: 'Path to Exile',
    mana_cost: '{W}',
    type_line: 'Instant',
    oracle_text: 'Exile target creature. Its controller may search their library for a basic land card.',
    power: null,
    toughness: null,
    loyalty: null,
    cmc: 1,
    is_land: false,
    palette: ['#8c7d56', '#2d281f', '#dfd0a3'],
    glyph: '⤢',
  },
  {
    name: 'Cyclonic Rift',
    mana_cost: '{1}{U}',
    type_line: 'Instant',
    oracle_text: 'Return target nonland permanent you don\'t control to its owner\'s hand. Overload {6}{U}.',
    power: null,
    toughness: null,
    loyalty: null,
    cmc: 2,
    is_land: false,
    palette: ['#14456e', '#091829', '#38bdf8'],
    glyph: '🌀',
  },
  {
    name: 'Chaos Warp',
    mana_cost: '{2}{R}',
    type_line: 'Instant',
    oracle_text: 'The owner of target permanent shuffles it into their library, then reveals the top card.',
    power: null,
    toughness: null,
    loyalty: null,
    cmc: 3,
    is_land: false,
    palette: ['#7d231c', '#290d0f', '#e05738'],
    glyph: '✺',
  },
];

function escapeXml(s: string): string {
  return s
    .replace(/&/g, '&amp;')
    .replace(/</g, '&lt;')
    .replace(/>/g, '&gt;')
    .replace(/"/g, '&quot;');
}

/** Generate a crisp high-res SVG data URI card image so stress mode renders real <img> elements 100% offline. */
function makeCardSvgDataUri(t: TemplateCard): string {
  const [c1, c2, c3] = t.palette;
  const ptBox =
    t.power !== null && t.toughness !== null
      ? `<rect x="134" y="246" width="52" height="24" rx="5" fill="#0b111c" stroke="#e2c37c" stroke-width="1.4"/><text x="160" y="263" text-anchor="middle" fill="#fef3c7" font-size="13" font-weight="800" font-family="system-ui,sans-serif">${escapeXml(t.power)}/${escapeXml(t.toughness)}</text>`
      : t.loyalty
        ? `<rect x="138" y="246" width="48" height="24" rx="8" fill="#21143d" stroke="#c084fc" stroke-width="1.4"/><text x="162" y="263" text-anchor="middle" fill="#f3e8ff" font-size="13" font-weight="800" font-family="system-ui,sans-serif">L ${escapeXml(t.loyalty)}</text>`
        : '';

  const svg = `<svg xmlns="http://www.w3.org/2000/svg" width="200" height="280" viewBox="0 0 200 280">
    <defs>
      <linearGradient id="bg" x1="0" y1="0" x2="1" y2="1">
        <stop offset="0%" stop-color="${c1}"/>
        <stop offset="55%" stop-color="${c2}"/>
        <stop offset="100%" stop-color="${c3}"/>
      </linearGradient>
      <radialGradient id="art" cx="50%" cy="42%" r="65%">
        <stop offset="0%" stop-color="${c3}"/>
        <stop offset="65%" stop-color="${c1}"/>
        <stop offset="100%" stop-color="#090d16"/>
      </radialGradient>
    </defs>
    <rect x="2" y="2" width="196" height="276" rx="12" fill="url(#bg)" stroke="#c8a862" stroke-opacity="0.55" stroke-width="2.5"/>
    <rect x="10" y="10" width="180" height="26" rx="5" fill="#090e18" fill-opacity="0.78" stroke="#ffffff" stroke-opacity="0.16"/>
    <text x="16" y="27" fill="#f8fafc" font-size="11.5" font-weight="700" font-family="Georgia,serif">${escapeXml(t.name.slice(0, 21))}</text>
    <text x="184" y="27" text-anchor="end" fill="#93c5fd" font-size="10" font-weight="700" font-family="system-ui,sans-serif">${escapeXml(t.mana_cost)}</text>
    <rect x="10" y="40" width="180" height="114" rx="5" fill="url(#art)" stroke="#ffffff" stroke-opacity="0.2"/>
    <circle cx="100" cy="96" r="38" fill="none" stroke="#fde68a" stroke-opacity="0.35" stroke-width="1.6"/>
    <circle cx="100" cy="96" r="26" fill="none" stroke="#7dd3fc" stroke-opacity="0.45" stroke-width="1.2" stroke-dasharray="4 3"/>
    <text x="100" y="109" text-anchor="middle" fill="#fef3c7" fill-opacity="0.9" font-size="38" font-family="system-ui,sans-serif">${escapeXml(t.glyph)}</text>
    <rect x="10" y="158" width="180" height="20" rx="4" fill="#090e18" fill-opacity="0.72"/>
    <text x="16" y="172" fill="#cbd5e1" font-size="9.5" font-weight="600" font-family="system-ui,sans-serif">${escapeXml(t.type_line.slice(0, 30))}</text>
    <rect x="10" y="182" width="180" height="84" rx="5" fill="#080c14" fill-opacity="0.68" stroke="#ffffff" stroke-opacity="0.1"/>
    <text x="16" y="200" fill="#e2e8f0" font-size="9.5" font-family="system-ui,sans-serif">${escapeXml(t.oracle_text.slice(0, 30))}</text>
    <text x="16" y="215" fill="#cbd5e1" font-size="9.5" font-family="system-ui,sans-serif">${escapeXml(t.oracle_text.slice(30, 60))}</text>
    <text x="16" y="230" fill="#94a3b8" font-size="9.5" font-family="system-ui,sans-serif">${escapeXml(t.oracle_text.slice(60, 90))}</text>
    ${ptBox}
  </svg>`;
  return `data:image/svg+xml;charset=utf-8,${encodeURIComponent(svg)}`;
}

function buildCatalog(): { entries: CardCatalogEntry[]; byName: Map<string, { cardId: number; card: CardRef }> } {
  const entries: CardCatalogEntry[] = [];
  const byName = new Map<string, { cardId: number; card: CardRef }>();
  CARD_TEMPLATES.forEach((t, idx) => {
    const cardId = idx + 1;
    const img = makeCardSvgDataUri(t);
    const card: CardRef = {
      name: t.name,
      scryfall_id: null,
      faces: [
        {
          name: t.name,
          image_uri: img,
          image_uri_small: img,
          image_uri_large: img,
          art_crop_uri: img,
          type_line: t.type_line,
          mana_cost: t.mana_cost,
          oracle_text: t.oracle_text,
          power: t.power,
          toughness: t.toughness,
          loyalty: t.loyalty,
        },
      ],
      type_line: t.type_line,
      mana_cost: t.mana_cost,
      oracle_text: t.oracle_text,
      power: t.power,
      toughness: t.toughness,
      loyalty: t.loyalty,
      cmc: t.cmc,
      is_land: t.is_land,
      is_permanent: !t.type_line.includes('Instant') && !t.type_line.includes('Sorcery'),
      is_token: Boolean(t.is_token),
      layout: t.is_token ? 'token' : 'normal',
    };
    entries.push({ card_id: cardId, card });
    byName.set(t.name, { cardId, card });
  });
  return { entries, byName };
}

export interface StressController {
  initialPayload: () => ServerViewPayload;
  dispatch: (seq: number, command: Command) => ServerViewPayload;
  triggerMassTap: () => ServerViewPayload;
}

const SEAT_DEFS = [
  { name: 'Zedruu (You)', commander: 'Zedruu the Greathearted', life: 34, basicLand: 'Island', token: 'Treasure' },
  { name: 'Liesa', commander: 'Liesa, Shroud of Dusk', life: 46, basicLand: 'Plains', token: 'Soldier' },
  { name: 'Ghyrson Starn', commander: 'Ghyrson Starn, Kelermorph', life: 28, basicLand: 'Mountain', token: 'Treasure' },
  { name: 'Golbez', commander: 'Golbez, Crystal Collector', life: 31, basicLand: 'Swamp', token: 'Treasure' },
  { name: 'Atraxa', commander: 'Atraxa, Praetors\' Voice', life: 42, basicLand: 'Forest', token: 'Soldier' },
  { name: 'Krenko', commander: 'Krenko, Mob Boss', life: 22, basicLand: 'Mountain', token: 'Goblin' },
];

/**
 * Offline 6-Player × 40-Permanent (240 total battlefield objects) Stress Test Controller.
 * Accessible via `?stress=6p` or the Lobby "6P Stress" button.
 */
export function createStressController(): StressController {
  const { entries: catalogEntries, byName } = buildCatalog();
  const catalogMap = new Map<number, CardRef>(catalogEntries.map((e) => [e.card_id, e.card]));

  let nextObjId = 1000;
  let nextStackId = 500;
  let nextLogId = 1;
  let version = 1;
  const undoHistory: TableView[] = [];

  const getTemplate = (name: string) => byName.get(name) ?? byName.get('Sol Ring')!;

  const makeObj = (
    seat: Seat,
    zone: VisibleObject['zone'],
    cardName: string,
    pos: Position,
    opts?: Partial<VisibleObject>,
  ): VisibleObject => {
    const { cardId } = getTemplate(cardName);
    return {
      id: nextObjId++,
      card: null, // Intentionally rely on card_catalog dedupe to verify Phase 1-3 catalog resolution!
      card_id: cardId,
      owner: seat,
      controller: seat,
      zone,
      tapped: false,
      prepared_spell: null,
      does_not_untap: false,
      face_down: false,
      active_face: 0,
      flipped: false,
      counters: {},
      attached_to: null,
      note: '',
      position: pos,
      z_index: nextObjId,
      hand_index: null,
      stack_count: 1,
      is_commander: false,
      revealed_to_all: false,
      revealed_to_seats: [],
      ...opts,
    };
  };

  const players: PlayerView[] = [];
  const commanderObjIdBySeat = new Map<Seat, number>();

  for (let s = 0; s < 6; s++) {
    const def = SEAT_DEFS[s];
    const bf: VisibleObject[] = [];

    // 1. Commander at top-left
    const cmdrObj = makeObj(s, ['Battlefield', s], def.commander, { x: 0.2, y: 0.14 }, {
      is_commander: true,
      counters: s === 4 ? { '+1/+1': 3 } : {},
    });
    bf.push(cmdrObj);
    commanderObjIdBySeat.set(s, cmdrObj.id);

    // 2. Attached Lightning Greaves tucked onto Commander
    bf.push(
      makeObj(s, ['Battlefield', s], 'Lightning Greaves', { x: 0.2, y: 0.14 }, {
        attached_to: cmdrObj.id,
      }),
    );

    // 3. 10 Creatures / Planeswalkers in top lane (total 12 incl. cmdr + equip)
    const creaturePool = ['Esper Sentinel', 'Niv-Mizzet, Parun', 'Tezzeret, Master of the Bridge', def.token, def.token, def.token, def.token, 'Esper Sentinel', def.token, def.token];
    creaturePool.forEach((cname, i) => {
      bf.push(
        makeObj(
          s,
          ['Battlefield', s],
          cname,
          { x: Math.round((1.35 + i * 0.96) * 100) / 100, y: 0.14 + (i % 2) * 0.22 },
          {
            tapped: i % 4 === 0,
            counters: cname === 'Tezzeret, Master of the Bridge' ? { loyalty: 5 } : i === 1 ? { '+1/+1': 2 } : {},
          },
        ),
      );
    });

    // 4. 13 Artifacts / Enchantments / Tokens in mid lane
    const midPool = [
      'Rhystic Study',
      'Smothering Tithe',
      'Propaganda',
      'Sol Ring',
      'Arcane Signet',
      'Treasure',
      'Treasure',
      'Treasure',
      'Treasure',
      'Treasure',
      'Treasure',
      'Sol Ring',
      'Arcane Signet',
    ];
    midPool.forEach((cname, i) => {
      bf.push(
        makeObj(
          s,
          ['Battlefield', s],
          cname,
          { x: Math.round((0.2 + i * 0.86) * 100) / 100, y: 1.44 + (i % 2) * 0.18 },
          { tapped: i === 3 || i === 4 },
        ),
      );
    });

    // 5. 15 Lands in bottom lane (total = 1 + 1 + 10 + 13 + 15 = 40 permanents per seat -> 240 total!)
    const landPool = [
      'Command Tower',
      def.basicLand,
      def.basicLand,
      def.basicLand,
      def.basicLand,
      def.basicLand,
      def.basicLand,
      'Island',
      'Plains',
      'Mountain',
      'Swamp',
      'Forest',
      def.basicLand,
      def.basicLand,
      def.basicLand,
    ];
    landPool.forEach((cname, i) => {
      bf.push(
        makeObj(
          s,
          ['Battlefield', s],
          cname,
          { x: Math.round((0.2 + i * 0.74) * 100) / 100, y: 2.74 + (i % 2) * 0.14 },
          { tapped: i < 5 },
        ),
      );
    });

    const hand: VisibleObject[] =
      s === 0
        ? [
            'Counterspell',
            'Path to Exile',
            'Swords to Plowshares',
            'Cyclonic Rift',
            'Chaos Warp',
            'Rhystic Study',
            'Smothering Tithe',
            'Island',
            'Plains',
          ].map((cname, idx) =>
            makeObj(0, ['Hand', 0], cname, { x: 0, y: 0 }, { hand_index: idx }),
          )
        : [];

    const graveyard = [makeObj(s, ['Graveyard', s], 'Chaos Warp', { x: 0, y: 0 })];
    const exile = [makeObj(s, ['Exile', s], 'Path to Exile', { x: 0, y: 0 })];

    players.push({
      seat: s,
      name: def.name,
      life: def.life,
      commander_damage: [],
      counters: s === 4 ? { experience: 4 } : {},
      commander_casts: [{ commander_name: def.commander, count: 1 }],
      auto_pass: ['Off'],
      mulligan_count: 0,
      library_count: 48,
      hand_count: s === 0 ? hand.length : 5,
      hand,
      revealed_hand_cards: s === 1 ? [getTemplate('Swords to Plowshares').card] : [],
      battlefield: bf,
      graveyard,
      exile,
      command: [],
    });
  }

  // 4 Stack items + 5 animated targeting arrows
  const stack: VisibleStackItem[] = [
    {
      id: nextStackId++,
      controller: 2,
      kind: ['Card', 9901],
      card: null,
      card_id: getTemplate('Counterspell').cardId,
      label: 'Counterspell',
      targets: [['Object', commanderObjIdBySeat.get(3)!]],
    },
    {
      id: nextStackId++,
      controller: 3,
      kind: ['Placeholder', { label: 'Golbez End-Step Surveil Trigger', source_object_id: commanderObjIdBySeat.get(3)! }],
      card: null,
      card_id: getTemplate('Golbez, Crystal Collector').cardId,
      label: 'Golbez Surveil Trigger',
      targets: [['Player', 0]],
    },
    {
      id: nextStackId++,
      controller: 4,
      kind: ['Placeholder', { label: 'Atraxa Proliferate Trigger', source_object_id: commanderObjIdBySeat.get(4)! }],
      card: null,
      card_id: getTemplate('Atraxa, Praetors\' Voice').cardId,
      label: 'Atraxa Proliferate',
      targets: [],
    },
    {
      id: nextStackId++,
      controller: 1,
      kind: ['Card', 9902],
      card: null,
      card_id: getTemplate('Swords to Plowshares').cardId,
      label: 'Swords to Plowshares',
      targets: [['Object', commanderObjIdBySeat.get(5)!]],
    },
  ];

  const arrows: Arrow[] = [
    { source: ['Stack_item', stack[0].id], target: ['Object', commanderObjIdBySeat.get(3)!] },
    { source: ['Stack_item', stack[3].id], target: ['Object', commanderObjIdBySeat.get(5)!] },
    { source: ['Object', commanderObjIdBySeat.get(5)!], target: ['Player', 0] },
    { source: ['Object', commanderObjIdBySeat.get(2)!], target: ['Object', commanderObjIdBySeat.get(3)!] },
    { source: ['Object', commanderObjIdBySeat.get(1)!], target: ['Player', 4] },
  ];

  let view: TableView = {
    viewer: ['Seat', 0],
    turn_number: 9,
    active_player: 0,
    step: ['First_main'],
    priority: 0,
    passed_seats: [],
    can_reopen_priority: true,
    players,
    stack,
    arrows,
    library_view: null,
    castable_ids: players[0].hand.slice(0, 6).map((o) => o.id),
    alerts: [],
  };

  let logs: VisibleLogEntry[] = [
    {
      id: nextLogId++,
      actor: null,
      kind: ['System'],
      text: '6-Player Stress Fixture active: 6 seats × 40 permanents = 240 battlefield objects.',
    },
    {
      id: nextLogId++,
      actor: 1,
      kind: ['Chat'],
      text: 'Liesa: "Hold Counterspell for Golbez and I won\'t swing at you!"',
    },
    {
      id: nextLogId++,
      actor: 2,
      kind: ['Action'],
      text: 'Ghyrson Starn cast Counterspell targeting Golbez.',
    },
  ];

  const cloneView = (v: TableView): TableView => JSON.parse(JSON.stringify(v)) as TableView;

  const findObjectLocation = (id: number): { seat: Seat; zone: 'battlefield' | 'hand' | 'graveyard' | 'exile' | 'command'; idx: number } | null => {
    for (const p of view.players) {
      for (const z of ['battlefield', 'hand', 'graveyard', 'exile', 'command'] as const) {
        const idx = p[z].findIndex((o) => o.id === id);
        if (idx >= 0) return { seat: p.seat, zone: z, idx };
      }
    }
    return null;
  };

  const pushLog = (actor: Seat | null, kind: VisibleLogEntry['kind'], text: string) => {
    logs = [...logs, { id: nextLogId++, actor, kind, text }];
  };

  const makePayload = (ackSeq: number | null, events: TableEvent[], catalogReset = false): ServerViewPayload => ({
    version: version++,
    can_undo: undoHistory.length > 0,
    ack_seq: ackSeq,
    catalog_reset: catalogReset,
    card_catalog: catalogReset ? catalogEntries : undefined,
    log_reset: catalogReset,
    view: cloneView(view),
    log: [...logs],
    events,
  });

  const dispatch = (seq: number, command: Command): ServerViewPayload => {
    const events: TableEvent[] = [];
    const kind = command[0];

    if (kind === 'Undo') {
      const prev = undoHistory.pop();
      if (prev) {
        view = prev;
        pushLog(0, ['Undo'], 'Undid last action.');
      }
      return makePayload(seq, events);
    }

    // Snapshot for Undo
    undoHistory.push(cloneView(view));
    if (undoHistory.length > 25) undoHistory.shift();

    switch (kind) {
      case 'Tap':
      case 'Untap': {
        const oid = command[1].object_id;
        const loc = findObjectLocation(oid);
        if (loc) {
          const obj = view.players[loc.seat][loc.zone][loc.idx];
          obj.tapped = kind === 'Tap';
          events.push(['Tapped', { object_id: oid, tapped: obj.tapped, seat: loc.seat }]);
        }
        break;
      }
      case 'Untap_all': {
        const p = view.players.find((pl) => pl.seat === command[1].seat);
        if (p) {
          for (const o of p.battlefield) {
            if (o.tapped && !o.does_not_untap) {
              o.tapped = false;
              events.push(['Tapped', { object_id: o.id, tapped: false, seat: p.seat }]);
            }
          }
          pushLog(p.seat, ['Action'], `${p.name} untapped all permanents.`);
        }
        break;
      }
      case 'Move_position': {
        const { object_id, position } = command[1];
        const loc = findObjectLocation(object_id);
        if (loc) {
          view.players[loc.seat][loc.zone][loc.idx].position = position;
        }
        break;
      }
      case 'Move_positions': {
        for (const [oid, pos] of command[1].moves) {
          const loc = findObjectLocation(oid);
          if (loc) {
            view.players[loc.seat][loc.zone][loc.idx].position = pos;
          }
        }
        break;
      }
      case 'Bring_to_front': {
        const loc = findObjectLocation(command[1].object_id);
        if (loc) {
          view.players[loc.seat][loc.zone][loc.idx].z_index = nextObjId++;
        }
        break;
      }
      case 'Reorder_hand': {
        const p = view.players[0];
        const byId = new Map(p.hand.map((o) => [o.id, o]));
        const nextHand: VisibleObject[] = [];
        command[1].order.forEach((id, idx) => {
          const o = byId.get(id);
          if (o) {
            o.hand_index = idx;
            nextHand.push(o);
            byId.delete(id);
          }
        });
        byId.forEach((o) => nextHand.push(o));
        p.hand = nextHand;
        break;
      }
      case 'Set_stack_count': {
        const loc = findObjectLocation(command[1].object_id);
        if (loc) {
          view.players[loc.seat][loc.zone][loc.idx].stack_count = Math.max(1, command[1].count);
        }
        break;
      }
      case 'Declare_attackers': {
        const { attacker_ids, target_seat } = command[1];
        for (const aid of attacker_ids) {
          const loc = findObjectLocation(aid);
          if (loc) {
            view.players[loc.seat][loc.zone][loc.idx].tapped = true;
            view.arrows.push({ source: ['Object', aid], target: ['Player', target_seat] });
          }
        }
        events.push(['Attackers_declared', { seat: 0, attacker_ids, target_seat }]);
        pushLog(0, ['Action'], `Declared ${attacker_ids.length} attacker(s) at ${view.players[target_seat]?.name ?? 'opponent'}.`);
        break;
      }
      case 'Adjust_life': {
        const p = view.players.find((pl) => pl.seat === command[1].seat);
        if (p) {
          const oldLife = p.life;
          p.life += command[1].delta;
          events.push(['Life_changed', { seat: p.seat, old_life: oldLife, new_life: p.life, delta: command[1].delta }]);
        }
        break;
      }
      case 'Set_life': {
        const p = view.players.find((pl) => pl.seat === command[1].seat);
        if (p) {
          const oldLife = p.life;
          p.life = command[1].life;
          events.push(['Life_changed', { seat: p.seat, old_life: oldLife, new_life: p.life, delta: p.life - oldLife }]);
        }
        break;
      }
      case 'Cast': {
        const oid = command[1].object_id;
        const loc = findObjectLocation(oid);
        if (loc) {
          const [obj] = view.players[loc.seat][loc.zone].splice(loc.idx, 1);
          const card = obj.card ?? (obj.card_id ? catalogMap.get(obj.card_id) ?? null : null);
          const stId = nextStackId++;
          view.stack.unshift({
            id: stId,
            controller: 0,
            kind: ['Card', obj.id],
            card: obj.card,
            card_id: obj.card_id,
            label: card?.name ?? 'Spell',
            targets: command[1].targets,
          });
          view.players[0].hand_count = view.players[0].hand.length;
          events.push(['Spell_cast', { stack_item_id: stId, object_id: obj.id, seat: 0, label: card?.name, targets: command[1].targets }]);
          pushLog(0, ['Action'], `Cast ${card?.name ?? 'spell'} onto the stack.`);
        }
        break;
      }
      case 'Resolve_top_of_stack': {
        const top = view.stack.shift();
        if (top) {
          events.push(['Stack_resolved', { stack_item_id: top.id, label: top.label }]);
          view.arrows = view.arrows.filter((a) => !(a.source[0] === 'Stack_item' && a.source[1] === top.id));
          pushLog(top.controller, ['Action'], `Resolved ${top.label}.`);
        }
        break;
      }
      case 'Counter_stack_item': {
        const idx = view.stack.findIndex((s) => s.id === command[1].stack_item_id);
        if (idx >= 0) {
          const [removed] = view.stack.splice(idx, 1);
          events.push(['Stack_countered', { stack_item_id: removed.id, label: removed.label }]);
          view.arrows = view.arrows.filter((a) => !(a.source[0] === 'Stack_item' && a.source[1] === removed.id));
          pushLog(0, ['Action'], `Countered ${removed.label}.`);
        }
        break;
      }
      case 'Add_stack_placeholder': {
        const stId = nextStackId++;
        view.stack.unshift({
          id: stId,
          controller: 0,
          kind: ['Placeholder', { label: command[1].label, source_object_id: command[1].source_object_id }],
          card: null,
          label: command[1].label,
          targets: command[1].targets,
        });
        events.push(['Spell_cast', { stack_item_id: stId, object_id: null, seat: 0, label: command[1].label, targets: command[1].targets }]);
        break;
      }
      case 'Move_object': {
        const { object_id, destination, face_down } = command[1];
        const loc = findObjectLocation(object_id);
        if (loc) {
          const [obj] = view.players[loc.seat][loc.zone].splice(loc.idx, 1);
          if (face_down !== null) obj.face_down = face_down;
          if (destination[0] === 'Battlefield') {
            const destSeat = destination[1].seat;
            obj.controller = destSeat;
            obj.zone = ['Battlefield', destSeat];
            obj.position = destination[1].position ?? { x: 2.5, y: 1.5 };
            view.players[destSeat]?.battlefield.push(obj);
          } else if (destination[0] === 'Hand') {
            obj.zone = ['Hand', destination[1]];
            view.players[destination[1]]?.hand.push(obj);
          } else if (destination[0] === 'Graveyard') {
            obj.zone = ['Graveyard', destination[1]];
            view.players[destination[1]]?.graveyard.unshift(obj);
          } else if (destination[0] === 'Exile') {
            obj.zone = ['Exile', destination[1]];
            view.players[destination[1]]?.exile.push(obj);
          } else if (destination[0] === 'Command') {
            obj.zone = ['Command', destination[1]];
            view.players[destination[1]]?.command.push(obj);
          }
          view.players[0].hand_count = view.players[0].hand.length;
        }
        break;
      }
      case 'Draw': {
        const p = view.players.find((pl) => pl.seat === command[1].seat);
        if (p) {
          for (let i = 0; i < command[1].count; i++) {
            const names = ['Counterspell', 'Path to Exile', 'Swords to Plowshares', 'Island', 'Sol Ring'];
            const pick = names[(nextObjId + i) % names.length];
            const cardObj = makeObj(p.seat, ['Hand', p.seat], pick, { x: 0, y: 0 }, { hand_index: p.hand.length });
            if (p.seat === 0) {
              p.hand.push(cardObj);
              view.castable_ids.push(cardObj.id);
            }
            p.hand_count = p.seat === 0 ? p.hand.length : p.hand_count + 1;
            p.library_count = Math.max(0, p.library_count - 1);
            events.push(['Moved', { object_id: cardObj.id, from_zone: ['Library', p.seat], to_zone: ['Hand', p.seat] }]);
          }
        }
        break;
      }
      case 'Create_token': {
        const createdIds: number[] = [];
        for (let i = 0; i < command[1].count; i++) {
          const obj: VisibleObject = {
            id: nextObjId++,
            card: command[1].card,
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
            position: command[1].position ?? { x: 2 + (i % 6) * 0.9, y: 1.5 },
            z_index: nextObjId,
            stack_count: 1,
            is_commander: false,
            revealed_to_all: false,
            revealed_to_seats: [],
          };
          view.players[0].battlefield.push(obj);
          createdIds.push(obj.id);
        }
        events.push(['Token_created', { object_ids: createdIds, seat: 0, name: command[1].card.name, count: createdIds.length }]);
        break;
      }
      case 'Pass_priority': {
        if (view.stack.length > 0) {
          const top = view.stack.shift()!;
          events.push(['Stack_resolved', { stack_item_id: top.id, label: top.label }]);
          view.arrows = view.arrows.filter((a) => !(a.source[0] === 'Stack_item' && a.source[1] === top.id));
          pushLog(0, ['Action'], `Passed priority — ${top.label} resolved.`);
        } else {
          const idx = ALL_STEPS.findIndex((s) => s.key === view.step[0]);
          const nextStep: StepName = ALL_STEPS[(idx + 1) % ALL_STEPS.length].key;
          view.step = [nextStep];
          events.push(['Priority_changed', { priority: 0 }]);
        }
        break;
      }
      case 'Set_step': {
        view.step = command[1].step;
        break;
      }
      case 'Next_step': {
        const idx = ALL_STEPS.findIndex((s) => s.key === view.step[0]);
        view.step = [ALL_STEPS[(idx + 1) % ALL_STEPS.length].key];
        break;
      }
      case 'End_turn': {
        view.turn_number += 1;
        view.active_player = (view.active_player + 1) % view.players.length;
        view.step = ['Untap'];
        events.push(['Turn_changed', { turn_number: view.turn_number, active_player: view.active_player }]);
        pushLog(view.active_player, ['Turn'], `Turn ${view.turn_number} begins.`);
        break;
      }
      case 'Clear_arrows': {
        view.arrows = [];
        break;
      }
      case 'Add_target_arrow': {
        const arrow = { source: command[1].source, target: command[1].target };
        view.arrows.push(arrow);
        events.push(['Arrow_added', { arrow }]);
        break;
      }
      case 'Chat': {
        pushLog(0, ['Chat'], `You: ${command[1].message}`);
        break;
      }
      default:
        break;
    }

    return makePayload(seq, events);
  };

  const triggerMassTap = (): ServerViewPayload => {
    const events: TableEvent[] = [];
    for (const p of view.players) {
      const sample = p.battlefield.slice(0, 4);
      for (const o of sample) {
        o.tapped = !o.tapped;
        events.push(['Tapped', { object_id: o.id, tapped: o.tapped, seat: p.seat }]);
      }
    }
    return makePayload(null, events);
  };

  return {
    initialPayload: () => makePayload(null, [], true),
    dispatch,
    triggerMassTap,
  };
}
