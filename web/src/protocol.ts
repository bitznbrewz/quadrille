// Single-source-of-truth TypeScript mirror of:
//   lib/table/types.mli
//   lib/table/view.mli
//   lib/table_server/protocol.mli
// Encoded in ppx_yojson_conv JSON format.

export type Seat = number;

export type Viewer = ['Seat', Seat] | ['Spectator'];

export type CounterMap = Record<string, number>;

/** Logical board coordinates in card units: x in 0..12, y in 0..4. */
export interface Position {
  x: number;
  y: number;
}

export const BOARD_LOGICAL_COLS = 12;
export const BOARD_LOGICAL_ROWS = 4;

export interface CardFace {
  name: string;
  image_uri: string | null;
  image_uri_small?: string | null;
  image_uri_large?: string | null;
  art_crop_uri: string | null;
  type_line: string;
  mana_cost: string;
  oracle_text: string;
  power: string | null;
  toughness: string | null;
  loyalty: string | null;
}

export interface CardRef {
  name: string;
  scryfall_id: string | null;
  faces: CardFace[];
  type_line: string;
  mana_cost: string;
  oracle_text: string;
  power: string | null;
  toughness: string | null;
  loyalty: string | null;
  cmc: number;
  is_land: boolean;
  is_permanent: boolean;
  is_token: boolean;
  layout: string;
}

export interface CardCatalogEntry {
  card_id: number;
  card: CardRef;
}

export type Zone =
  | ['Library', Seat]
  | ['Hand', Seat]
  | ['Battlefield', Seat]
  | ['Graveyard', Seat]
  | ['Exile', Seat]
  | ['Command', Seat]
  | ['Stack'];

export type ZoneDestination =
  | ['Library_top', Seat]
  | ['Library_bottom', Seat]
  | ['Library_index', { seat: Seat; index: number }]
  | ['Hand', Seat]
  | ['Battlefield', { seat: Seat; position: Position | null }]
  | ['Graveyard', Seat]
  | ['Exile', Seat]
  | ['Command', Seat]
  | ['Stack'];

export type Target = ['Object', number] | ['Player', Seat] | ['Stack_item', number];

export type ArrowSource = ['Stack_item', number] | ['Object', number];

export interface Arrow {
  source: ArrowSource;
  target: Target;
}

export type RevealAudience = ['Everyone'] | ['Seats', Seat[]];

export type AutoPassMode =
  | ['Off']
  | ['Until_stack_changes']
  | ['Until_end_of_turn']
  | ['Until_my_next_turn'];

export type StepName =
  | 'Untap'
  | 'Upkeep'
  | 'Draw'
  | 'First_main'
  | 'Beginning_of_combat'
  | 'Declare_attackers'
  | 'Declare_blockers'
  | 'Combat_damage'
  | 'End_of_combat'
  | 'Second_main'
  | 'End_step'
  | 'Cleanup';

export type Step = [StepName];

export const ALL_STEPS: { key: StepName; label: string; short: string }[] = [
  { key: 'Untap', label: 'Untap', short: 'Untap' },
  { key: 'Upkeep', label: 'Upkeep', short: 'Upk' },
  { key: 'Draw', label: 'Draw', short: 'Draw' },
  { key: 'First_main', label: 'Main 1', short: 'M1' },
  { key: 'Beginning_of_combat', label: 'Begin Combat', short: 'Cmbt' },
  { key: 'Declare_attackers', label: 'Attackers', short: 'Atk' },
  { key: 'Declare_blockers', label: 'Blockers', short: 'Blk' },
  { key: 'Combat_damage', label: 'Damage', short: 'Dmg' },
  { key: 'End_of_combat', label: 'End Combat', short: 'EoC' },
  { key: 'Second_main', label: 'Main 2', short: 'M2' },
  { key: 'End_step', label: 'End Step', short: 'End' },
  { key: 'Cleanup', label: 'Cleanup', short: 'Cln' },
];

export interface RulesObjectStatus {
  attraction_lights: number[];
  midway: string[];
  ring_bearer: boolean;
  class_level: number | null;
  foretold: boolean;
  suspended: number | null;
}

export interface RulesPlayerStatus {
  attraction_deck_count: number;
  junkyard: string[];
  visits_this_turn: number;
  last_visit: { rolls: number[]; result: number; attractions: string[] } | null;
  wishboard_count: number;
  tickets: number;
  ring_level: number;
  restricted_mana: [string, string[]][];
}

export interface VisibleObject {
  id: number;
  card: CardRef | null;
  card_id?: number | null;
  owner: Seat;
  controller: Seat;
  zone: Zone;
  tapped: boolean;
  prepared_spell: string | null;
  rules_status?: RulesObjectStatus | null;
  does_not_untap: boolean;
  face_down: boolean;
  active_face: number;
  flipped: boolean;
  counters: CounterMap;
  attached_to: number | null;
  note: string;
  position: Position;
  z_index?: number;
  hand_index?: number | null;
  stack_count?: number;
  is_commander: boolean;
  revealed_to_all: boolean;
  revealed_to_seats: Seat[];
}

export type StackItemKind =
  | ['Card', number]
  | ['Placeholder', { label: string; source_object_id: number | null }];

export interface VisibleStackItem {
  id: number;
  controller: Seat;
  kind: StackItemKind;
  card: CardRef | null;
  card_id?: number | null;
  label: string;
  targets: Target[];
}

export interface LibraryPeekCard {
  index: number;
  card: CardRef;
}

export interface LibraryView {
  seat: Seat;
  total_count: number;
  is_full_search: boolean;
  cards: LibraryPeekCard[];
}

export interface CommanderDamageEntry {
  from_seat: Seat;
  commander_name: string;
  damage: number;
}

export interface CommanderCastEntry {
  commander_name: string;
  count: number;
}

export interface PlayerView {
  seat: Seat;
  name: string;
  life: number;
  commander_damage: CommanderDamageEntry[];
  counters: CounterMap;
  commander_casts: CommanderCastEntry[];
  emblems?: string[];
  rules_status?: RulesPlayerStatus | null;
  auto_pass: AutoPassMode;
  mulligan_count: number;
  library_count: number;
  revealed_library_top?: CardRef | null;
  hand_count: number;
  hand: VisibleObject[];
  revealed_hand_cards: CardRef[];
  battlefield: VisibleObject[];
  graveyard: VisibleObject[];
  exile: VisibleObject[];
  command: VisibleObject[];
}

export interface TableView {
  viewer: Viewer;
  turn_number: number;
  active_player: Seat;
  step: Step;
  priority: Seat | null;
  passed_seats: Seat[];
  can_reopen_priority: boolean;
  players: PlayerView[];
  stack: VisibleStackItem[];
  arrows: Arrow[];
  library_view: LibraryView | null;
  castable_ids: number[];
  alerts: string[];
}

export type LogKind = ['Action'] | ['Chat'] | ['Turn'] | ['Undo'] | ['System'];

export interface VisibleLogEntry {
  id: number;
  actor: Seat | null;
  kind: LogKind;
  text: string;
}

export type WireTableEvent =
  | ['Moved', { object_id: number | null; old_object_id: number | null; from_zone: Zone; to_zone: Zone; seat: Seat }]
  | ['Tapped', { object_id: number; tapped: boolean; seat: Seat }]
  | ['Life_changed', { seat: Seat; delta: number; new_life: number }]
  | ['Spell_cast', { stack_item_id: number; object_id: number | null; seat: Seat; label: string; targets: Target[] }]
  | ['Stack_resolved', { stack_item_id: number; label: string }]
  | ['Stack_countered', { stack_item_id: number; label: string }]
  | ['Turn_changed', { turn_number: number; active_player: Seat; step: Step }]
  | ['Priority_changed', { priority: Seat | null }]
  | ['Token_created', { object_ids: number[]; seat: Seat; name: string; count: number }]
  | ['Counter_changed', { object_id: number; counter: string; delta: number; new_value: number }]
  | ['Attackers_declared', { seat: Seat; attacker_ids: number[]; target_seat: Seat }]
  | ['Arrow_added', { arrow: Arrow }]
  | ['Chat_posted', { seat: Seat; message: string }];

export type TableEvent =
  | ['Moved', { object_id?: number | null; old_object_id?: number | null; from_zone?: Zone; to_zone?: Zone; seat?: Seat }]
  | ['Tapped', { object_id: number; tapped: boolean; seat: Seat }]
  | ['Life_changed', { seat: Seat; delta: number; new_life: number; old_life?: number }]
  | ['Spell_cast', { stack_item_id: number; object_id?: number | null; seat: Seat; label?: string; targets?: Target[] }]
  | ['Stack_resolved', { stack_item_id: number; label?: string }]
  | ['Stack_countered', { stack_item_id: number; label?: string }]
  | ['Turn_changed', { turn_number: number; active_player: Seat; step?: Step }]
  | ['Priority_changed', { priority: Seat | null }]
  | ['Token_created', { object_ids: number[]; seat: Seat; name?: string; count?: number }]
  | ['Counter_changed', { object_id: number; counter: string; delta: number; new_value?: number }]
  | ['Attackers_declared', { seat: Seat; attacker_ids: number[]; target_seat: Seat }]
  | ['Arrow_added', { arrow: Arrow }]
  | ['Chat_posted', { seat: Seat; message: string }];

export type Command =
  | ['Load_deck', { commanders: CardRef[]; mainboard: CardRef[]; shuffle_and_draw_opening: boolean }]
  | ['Move_object', { object_id: number; destination: ZoneDestination; face_down: boolean | null }]
  | ['Move_from_library', { seat: Seat; index: number; destination: ZoneDestination; face_down: boolean | null }]
  | ['Reorder_library_top', { seat: Seat; new_order: number[] }]
  | ['Move_position', { object_id: number; position: Position }]
  | ['Move_positions', { moves: Array<[number, Position]> }]
  | ['Bring_to_front', { object_id: number }]
  | ['Reorder_hand', { order: number[] }]
  | ['Set_stack_count', { object_id: number; count: number }]
  | ['Declare_attackers', { attacker_ids: number[]; target_seat: number }]
  | ['Draw', { seat: Seat; count: number }]
  | ['Shuffle', { seat: Seat }]
  | ['Mill', { seat: Seat; count: number }]
  | ['Look_top_library', { count: number }]
  | ['Search_library']
  | ['Close_library_view']
  | ['Reveal_objects', { object_ids: number[]; audience: RevealAudience }]
  | ['Reveal_hand', { audience: RevealAudience }]
  | ['Hide_reveal', { object_id: number }]
  | ['Tap', { object_id: number }]
  | ['Untap', { object_id: number }]
  | ['Untap_all', { seat: Seat }]
  | ['Set_does_not_untap', { object_id: number; does_not_untap: boolean }]
  | ['Set_object_counter', { object_id: number; counter: string; value: number }]
  | ['Adjust_object_counter', { object_id: number; counter: string; delta: number }]
  | ['Set_player_counter', { seat: Seat; counter: string; value: number }]
  | ['Adjust_player_counter', { seat: Seat; counter: string; delta: number }]
  | ['Set_life', { seat: Seat; life: number }]
  | ['Adjust_life', { seat: Seat; delta: number }]
  | [
      'Adjust_commander_damage',
      {
        target_seat: Seat;
        source_seat: Seat;
        commander_name: string;
        delta: number;
        also_adjust_life: boolean;
      },
    ]
  | ['Adjust_commander_casts', { seat: Seat; commander_name: string; delta: number }]
  | ['Create_token', { card: CardRef; count: number; position: Position | null }]
  | ['Copy_object', { object_id: number; position: Position | null }]
  | ['Remove_token', { object_id: number }]
  | ['Attach', { object_id: number; target_object_id: number }]
  | ['Detach', { object_id: number }]
  | ['Set_face_down', { object_id: number; face_down: boolean }]
  | ['Transform', { object_id: number }]
  | ['Flip', { object_id: number }]
  | ['Change_controller', { object_id: number; new_controller: Seat }]
  | ['Set_note', { object_id: number; note: string }]
  | ['Cast', { object_id: number; targets: Target[] }]
  | ['Add_stack_placeholder', { label: string; source_object_id: number | null; targets: Target[] }]
  | ['Add_target_arrow', { source: ArrowSource; target: Target }]
  | ['Remove_target_arrow', { source: ArrowSource; target: Target }]
  | ['Clear_arrows']
  | ['Pass_priority']
  | ['Reopen_priority']
  | ['Set_auto_pass', { mode: AutoPassMode }]
  | ['Resolve_top_of_stack']
  | ['Counter_stack_item', { stack_item_id: number }]
  | ['Next_step']
  | ['Set_step', { step: Step }]
  | ['End_turn']
  | ['Mulligan', { free: boolean }]
  | ['Roll_die', { sides: number }]
  | ['Flip_coin']
  | ['Chat', { message: string }]
  | ['Undo'];

export type BotPersona = ['Politician'] | ['Archenemy'] | ['Timmy'] | ['Control'];
export type BotPersonaName = BotPersona[0];

export type BotEngine = ['Heuristic'] | ['Sparky_llm'];
export type BotEngineName = BotEngine[0];

export type BotDeckSource =
  | ['Preset', { preset_id: string }]
  | ['Custom_decklist', { decklist_text: string }];

export type BotControlAction = ['Pause'] | ['Resume'] | ['Remove'];

export interface BotPresetDeck {
  id: string;
  name: string;
  commander: string;
  source_label: string;
}

export interface BotSeatInfo {
  seat: Seat;
  name: string;
  persona: BotPersona;
  engine: BotEngine;
  deck_name: string;
  paused: boolean;
  status: string;
}

export interface QueuedBotConfig {
  name?: string;
  persona: BotPersonaName;
  engine: BotEngineName;
  deck: BotDeckSource;
  deckLabel: string;
  spark_host?: string;
}

/* ==================== RULES-ENFORCED CR ENGINE PROTOCOL ==================== */

export type RulesMode = ['Manual'] | ['Rules_enforced'];

export type RulesGamePhase =
  | ['Lobby']
  | ['Active']
  | ['Finished', { winner: Seat | null; reason: string }];

export type RulesStandingYield =
  | ['Until_my_turn']
  | ['Until_combat']
  | ['Wake_on_high_leverage'];

export type RulesTarget =
  | ['Player', Seat]
  | ['Permanent', number]
  | ['Stack_item', number];

export type RulesLegalChoiceKind =
  | ['Pass']
  | ['Play_land', { card_id: number; card_name: string }]
  | [
      'Cast_spell',
      {
        card_id: number;
        card_name: string;
        from_command_zone: boolean;
        effective_mana_value: number;
        target: RulesTarget | null;
      },
    ]
  | [
      'Special_action',
      {
        card_id: number;
        card_name: string;
        action: ['Foretell'] | ['Suspend', number];
        cost: string;
      },
    ];

export interface RulesLegalChoice {
  index: number;
  kind: RulesLegalChoiceKind;
  description: string;
}

// Additional costs append bracketed annotations to the spell's name.
export function isPreparedCast(kind: RulesLegalChoice['kind'], spell?: string | null): boolean {
  return !!spell && kind[0] === 'Cast_spell'
    && (kind[1].card_name === spell || kind[1].card_name.startsWith(`${spell} [`));
}

// A mana sacrifice resolves immediately. Give the player a chance to
// cancel before submitting a one-option activation from the board.
export function needsTargetOrChoiceConfirmation(choices: readonly RulesLegalChoice[]): boolean {
  if (choices.length !== 1) return choices.length > 1;
  const { kind } = choices[0];
  return kind[0] === 'Special_action' || (kind[0] === 'Cast_spell' &&
    (kind[1].target !== null || kind[1].card_name.includes(' — Sacrifice: Add ')));
}

// A single permanent may offer both a prepared spell and one or more
// activations. Keep all choices in the picker, with CAST taking precedence.
export function rulesPlayLabels(
  choices: readonly RulesLegalChoice[],
  battlefield: readonly VisibleObject[],
): Map<number, string> {
  const prepared = new Map(battlefield.map((o) => [o.id, o.prepared_spell]));
  const labels = new Map<number, string>();
  for (const { kind } of choices) {
    if (kind[0] === 'Play_land') {
      labels.set(kind[1].card_id, 'LAND');
    } else if (kind[0] === 'Special_action' && !labels.has(kind[1].card_id)) {
      labels.set(kind[1].card_id, kind[1].action[0].toUpperCase());
    } else if (kind[0] === 'Cast_spell') {
      const { card_id } = kind[1];
      if (!prepared.has(card_id) || isPreparedCast(kind, prepared.get(card_id))) {
        labels.set(card_id, 'CAST');
      } else if (!labels.has(card_id)) {
        labels.set(card_id, 'ACT');
      }
    }
  }
  return labels;
}

export type OpeningHandStage = ['Decide'] | ['Bottom'];

export interface MulliganSeatStatus {
  seat: Seat;
  mulligans_taken: number;
  kept: boolean;
}

export type RulesPrompt =
  | ['Priority', { choices: RulesLegalChoice[] }]
  | ['Declare_attackers', { eligible_attackers: number[]; legal_defenders: Seat[] }]
  | ['Declare_blockers', { incoming_attackers: number[]; eligible_blockers: number[] }]
  | [
      'Choose_options',
      { header: string; min_choices: number; max_choices: number; options: string[] },
    ]
  | [
      'Opening_hand',
      {
        stage: OpeningHandStage;
        mulligans_taken: number;
        next_mulligan_free: boolean;
        can_mulligan: boolean;
        bottom_count: number;
        hand_card_ids: number[];
      },
    ];

export interface RulesAttackAssignment {
  attacker: number;
  defender: Seat;
}

export interface RulesBlockAssignment {
  blocker: number;
  attacker: number;
}

export type ManaColor = 'W' | 'U' | 'B' | 'R' | 'G';

export interface PaymentRequest {
  index: number;
  leave_open: [ManaColor][];
}

export interface PaymentPreview {
  tapped: number[];
  spent: number[];
  life_paid: number;
  open_sources: number;
  needs_choice: boolean;
  is_activation: boolean;
  is_special_action?: boolean;
}

export type RulesAction =
  | ['Pass', { standing_yield?: RulesStandingYield | null }]
  | ['Choose_legal_index', { index: number }]
  | ['Choose_with_mana', PaymentRequest]
  | ['Declare_attackers', { assignments: RulesAttackAssignment[] }]
  | ['Declare_blockers', { assignments: RulesBlockAssignment[] }]
  | ['Choose_option_indices', { indices: number[] }];

export interface RulesSeatReadiness {
  seat: Seat;
  name: string;
  is_bot: boolean;
  deck_name: string | null;
  commander_name: string | null;
  deck_valid: boolean;
  deck_error: string | null;
  coverage?: DeckCoverageSummary | null;
}

export interface RulesPlayerMeta {
  seat: Seat;
  alive: boolean;
  open_mana_sources: number;
  mana_pool: [string, number][];
  // Only the owner receives identities. Counts are public in RulesPlayerStatus.
  wishboard?: string[];
  standing_yield: RulesStandingYield | null;
  hold_priority: boolean;
}

export interface RulesCombatState {
  attackers: RulesAttackAssignment[];
  blockers: RulesBlockAssignment[];
}

export type RoomRecoveryKind =
  | ['Legacy_disconnected_seats']
  | ['Rules_replay_failed']
  | ['Manual_bots_unavailable'];

export interface RoomRecoveryNotice {
  kind: RoomRecoveryKind;
  message: string;
  disconnected_seats?: Seat[];
  can_reset_to_rules_lobby?: boolean;
}

export interface RulesStateView {
  mode: RulesMode;
  phase: RulesGamePhase;
  seats_readiness: RulesSeatReadiness[];
  can_start: boolean;
  start_blocker: string | null;
  awaiting_seat: Seat | null;
  pending_prompt: RulesPrompt | null;
  decision_id: number | null;
  playable_card_ids: number[];
  playable_library_top_id?: number | null;
  my_standing_yield: RulesStandingYield | null;
  my_hold_priority: boolean;
  players_meta: RulesPlayerMeta[];
  combat: RulesCombatState;
  auto_passes_compressed: number;
  mulligan_status?: MulliganSeatStatus[];
  recovery_notice?: RoomRecoveryNotice | null;
}

export function formatStandingYield(y: RulesStandingYield | null): string {
  if (!y) return '';
  if (y[0] === 'Until_my_turn') return 'Until my turn';
  if (y[0] === 'Until_combat') return 'Until combat';
  return 'Smart yield';
}

export type ClientMsg =
  | [
      'Hello',
      {
        room: string;
        name: string;
        token?: string;
        max_seats?: number;
        as_spectator?: boolean;
      },
    ]
  | ['Command', { seq: number; command: Command }]
  | ['Import_deck', { seq: number; decklist_text: string; shuffle_and_draw_opening: boolean }]
  | [
      'Add_bot',
      {
        seq: number;
        name?: string;
        persona: BotPersona;
        engine: BotEngine;
        deck: BotDeckSource;
        spark_host?: string;
      },
    ]
  | ['Control_bot', { seq: number; seat: Seat; action: BotControlAction }]
  | ['List_bot_presets', { seq: number }]
  | ['Set_rules_mode', { seq: number; mode: RulesMode }]
  | ['Init_rules_mode', { seq: number; mode: RulesMode }]
  | ['Load_preset_deck', { seq: number; preset_id: string }]
  | ['Fill_bots_and_start_rules', { seq: number; engine: BotEngine }]
  | ['Start_rules_game', { seq: number; seed?: number | null }]
  | ['Rules_action', { seq: number; decision_id: number; action: RulesAction }]
  | ['Preview_payment', { seq: number; decision_id: number; payment: PaymentRequest }]
  | ['Set_rules_standing_yield', { seq: number; standing_yield?: RulesStandingYield | null }]
  | ['Set_rules_hold_priority', { seq: number; hold_priority: boolean }]
  | ['Set_max_seats', { seq: number; max_seats: number }]
  | [
      'Compile_missing_cards',
      {
        seq: number;
        compile_catalog: boolean;
        compile_rules: boolean;
        target_seat?: Seat | null;
      },
    ]
  | [
      'Request_engine_upgrade',
      {
        seq: number;
        target_seat?: Seat | null;
      },
    ]
  | ['Reset_to_rules_lobby', { seq: number }]
  | ['Ping', { ts: number }];

export interface ServerViewPayload {
  version: number;
  can_undo: boolean;
  ack_seq?: number | null;
  catalog_reset?: boolean;
  card_catalog?: CardCatalogEntry[];
  log_reset?: boolean;
  view: TableView;
  log: VisibleLogEntry[];
  events?: TableEvent[];
}

// Opted-in sockets only. No catalog, board or reset changes since version - 1.
export interface ManualChatDelta {
  version: number;
  can_undo: boolean;
  ack_seq: number | null;
  log: VisibleLogEntry[];
  events: WireTableEvent[];
}

export interface DeckBracketSummary {
  minimum_bracket: number;
  estimated_bracket: number;
  tier_name: string;
  short_label: string;
  expected_turns: string;
  power_score: number;
  game_changers: string[];
  permanent_fast_mana_game_changers?: string[];
  mass_land_denial: string[];
  extra_turns: string[];
  extra_turn_chaining: boolean;
  two_card_combos: string[];
  downgrade_suggestions: string[];
  summary: string;
}

export interface DeckCoverageSummary {
  total_unique: number;
  catalog_covered: number;
  missing_catalog_cards: string[];
  rules_full: number;
  rules_partial: number;
  rules_fallback: number;
  rules_runtime_compiled: number;
  missing_rules_cards: string[];
  partial_rules_cards: [string, string][];
  sparky_configured: boolean;
  upgrade_webhook_configured?: boolean;
  upgrade_requested_cards?: string[];
}

export type CompiledRulesStatus =
  | ['Builtin']
  | ['Full']
  | ['Partial']
  | ['Failed']
  | ['Skipped'];

export type CompileStage =
  | ['Queued']
  | ['Fetching_rulings']
  | ['Compiling']
  | ['Validating']
  | ['Persisting']
  | ['Complete'];

export function formatCompiledRulesStatus(status: CompiledRulesStatus): string {
  switch (status[0]) {
    case 'Builtin':
      return 'Built-in';
    case 'Full':
      return 'Full';
    case 'Partial':
      return 'Partial';
    case 'Failed':
      return 'Failed';
    case 'Skipped':
      return 'Skipped';
    default: {
      const _exhaustive: never = status[0];
      return String(_exhaustive);
    }
  }
}

export function formatCompileStage(stage: CompileStage | null): string {
  if (!stage) return 'Forging';
  switch (stage[0]) {
    case 'Queued':
      return 'Warming anvil';
    case 'Fetching_rulings':
      return 'Fetching rulings';
    case 'Compiling':
      return 'Forging';
    case 'Validating':
      return 'Validating';
    case 'Persisting':
      return 'Saving';
    case 'Complete':
      return 'Complete';
    default: {
      const _exhaustive: never = stage[0];
      return String(_exhaustive);
    }
  }
}

export interface CompiledCardReport {
  card_name: string;
  catalog_added: boolean;
  catalog_roles: string[];
  rules_status: CompiledRulesStatus;
  rules_omissions?: string | null;
  summary: string;
  sexp_preview?: string | null;
  warnings: string[];
}

export type ServerMsg =
  | ['Welcome', { room: string; viewer: Viewer; token: string | null; max_seats: number }]
  | ['View', ServerViewPayload]
  | ['Manual_chat_delta', ManualChatDelta]
  | ['Log', { entries: VisibleLogEntry[] }]
  | [
      'Bots',
      {
        bots: BotSeatInfo[];
        max_seats: number;
        sparky_default_host: string;
        presets: BotPresetDeck[];
        has_human_players: boolean;
      },
    ]
  | ['Rules_state', RulesStateView]
  | ['Payment_preview', { seq: number; decision_id: number; preview: PaymentPreview }]
  | [
      'Import_result',
      {
        seq: number;
        imported_cards: number;
        warnings: string[];
        bracket?: DeckBracketSummary | null;
        coverage?: DeckCoverageSummary | null;
      },
    ]
  | [
      'Compile_missing_progress',
      {
        seq: number;
        completed: number;
        total: number;
        current_card: string | null;
        stage: CompileStage;
      },
    ]
  | [
      'Compile_missing_result',
      {
        seq: number;
        catalog_added: number;
        rules_compiled: number;
        rules_failed: number;
        results: CompiledCardReport[];
        updated_bracket?: DeckBracketSummary | null;
        updated_coverage?: DeckCoverageSummary | null;
        warnings: string[];
      },
    ]
  | [
      'Engine_upgrade_result',
      {
        seq: number;
        submitted_cards: string[];
        already_requested_cards: string[];
        message: string;
        updated_coverage?: DeckCoverageSummary | null;
      },
    ]
  | ['Error', { seq: number | null; message: string }]
  | ['Pong', { ts: number }];

export function makeTokenCardRef(params: {
  name: string;
  type_line: string;
  oracle_text: string;
  power?: string;
  toughness?: string;
}): CardRef {
  const power = params.power?.trim() ? params.power.trim() : null;
  const toughness = params.toughness?.trim() ? params.toughness.trim() : null;
  const face: CardFace = {
    name: params.name,
    image_uri: null,
    image_uri_small: null,
    image_uri_large: null,
    art_crop_uri: null,
    type_line: params.type_line,
    mana_cost: '',
    oracle_text: params.oracle_text,
    power,
    toughness,
    loyalty: null,
  };
  return {
    name: params.name,
    scryfall_id: null,
    faces: [face],
    type_line: params.type_line,
    mana_cost: '',
    oracle_text: params.oracle_text,
    power,
    toughness,
    loyalty: null,
    cmc: 0,
    is_land: params.type_line.toLowerCase().includes('land'),
    is_permanent: true,
    is_token: true,
    layout: 'token',
  };
}

export function activeFace(card: CardRef, activeFaceIndex: number): CardFace {
  return (
    card.faces[activeFaceIndex] ??
    card.faces[0] ?? {
      name: card.name,
      image_uri: null,
      image_uri_small: null,
      image_uri_large: null,
      art_crop_uri: null,
      type_line: card.type_line,
      mana_cost: card.mana_cost,
      oracle_text: card.oracle_text,
      power: card.power,
      toughness: card.toughness,
      loyalty: card.loyalty,
    }
  );
}

/** Pick the optimal image URL for the requested display tier. */
export function faceImageUrl(
  face: CardFace | null | undefined,
  size: 'small' | 'normal' | 'large',
): string | null {
  if (!face) return null;
  if (size === 'small') {
    return face.image_uri_small ?? face.image_uri ?? face.image_uri_large ?? null;
  }
  if (size === 'large') {
    return face.image_uri_large ?? face.image_uri ?? face.image_uri_small ?? null;
  }
  return face.image_uri ?? face.image_uri_large ?? face.image_uri_small ?? null;
}

/** Resolve card metadata from an object/stack item, falling back to the catalog map. */
export function resolveCard(
  item: { card?: CardRef | null; card_id?: number | null } | null | undefined,
  catalog?: ReadonlyMap<number, CardRef>,
): CardRef | null {
  if (!item) return null;
  if (item.card) return item.card;
  if (item.card_id !== undefined && item.card_id !== null && catalog) {
    return catalog.get(item.card_id) ?? null;
  }
  return null;
}

/**
 * Detect whether a battlefield's positions use legacy 0..100 percentages rather than
 * logical 0..12 x 0..4 card units, and normalize cleanly into logical card units.
 */
export function detectLegacyPercentCoords(objects: VisibleObject[]): boolean {
  for (let i = 0; i < objects.length; i++) {
    const p = objects[i].position;
    if (p.x > 16 || p.y > 8) return true;
  }
  return false;
}

export function normalizeBoardPosition(pos: Position, isLegacyPercent: boolean): Position {
  if (!isLegacyPercent) {
    return {
      x: Math.max(0, Math.min(BOARD_LOGICAL_COLS - 0.5, pos.x)),
      y: Math.max(0, Math.min(BOARD_LOGICAL_ROWS - 0.4, pos.y)),
    };
  }
  return {
    x: Math.max(0, Math.min(BOARD_LOGICAL_COLS - 0.8, (pos.x / 100) * BOARD_LOGICAL_COLS)),
    y: Math.max(0, Math.min(BOARD_LOGICAL_ROWS - 0.6, (pos.y / 100) * BOARD_LOGICAL_ROWS)),
  };
}

export function viewerSeat(viewer: Viewer): Seat | null {
  return viewer[0] === 'Seat' ? viewer[1] : null;
}

export const cmd = {
  moveObject: (object_id: number, destination: ZoneDestination, face_down: boolean | null = null): Command => [
    'Move_object',
    { object_id, destination, face_down },
  ],
  moveFromLibrary: (
    seat: Seat,
    index: number,
    destination: ZoneDestination,
    face_down: boolean | null = null,
  ): Command => ['Move_from_library', { seat, index, destination, face_down }],
  reorderLibraryTop: (seat: Seat, new_order: number[]): Command => [
    'Reorder_library_top',
    { seat, new_order },
  ],
  movePosition: (object_id: number, position: Position): Command => ['Move_position', { object_id, position }],
  movePositions: (moves: Array<[number, Position]>): Command => ['Move_positions', { moves }],
  bringToFront: (object_id: number): Command => ['Bring_to_front', { object_id }],
  reorderHand: (order: number[]): Command => ['Reorder_hand', { order }],
  setStackCount: (object_id: number, count: number): Command => ['Set_stack_count', { object_id, count }],
  declareAttackers: (attacker_ids: number[], target_seat: number): Command => [
    'Declare_attackers',
    { attacker_ids, target_seat },
  ],
  draw: (seat: Seat, count = 1): Command => ['Draw', { seat, count }],
  shuffle: (seat: Seat): Command => ['Shuffle', { seat }],
  mill: (seat: Seat, count = 1): Command => ['Mill', { seat, count }],
  lookTopLibrary: (count: number): Command => ['Look_top_library', { count }],
  searchLibrary: (): Command => ['Search_library'],
  closeLibraryView: (): Command => ['Close_library_view'],
  revealObjects: (object_ids: number[], audience: RevealAudience): Command => [
    'Reveal_objects',
    { object_ids, audience },
  ],
  revealHand: (audience: RevealAudience): Command => ['Reveal_hand', { audience }],
  hideReveal: (object_id: number): Command => ['Hide_reveal', { object_id }],
  tap: (object_id: number): Command => ['Tap', { object_id }],
  untap: (object_id: number): Command => ['Untap', { object_id }],
  untapAll: (seat: Seat): Command => ['Untap_all', { seat }],
  setDoesNotUntap: (object_id: number, does_not_untap: boolean): Command => [
    'Set_does_not_untap',
    { object_id, does_not_untap },
  ],
  setObjectCounter: (object_id: number, counter: string, value: number): Command => [
    'Set_object_counter',
    { object_id, counter, value },
  ],
  adjustObjectCounter: (object_id: number, counter: string, delta: number): Command => [
    'Adjust_object_counter',
    { object_id, counter, delta },
  ],
  setPlayerCounter: (seat: Seat, counter: string, value: number): Command => [
    'Set_player_counter',
    { seat, counter, value },
  ],
  adjustPlayerCounter: (seat: Seat, counter: string, delta: number): Command => [
    'Adjust_player_counter',
    { seat, counter, delta },
  ],
  setLife: (seat: Seat, life: number): Command => ['Set_life', { seat, life }],
  adjustLife: (seat: Seat, delta: number): Command => ['Adjust_life', { seat, delta }],
  adjustCommanderDamage: (
    target_seat: Seat,
    source_seat: Seat,
    commander_name: string,
    delta: number,
    also_adjust_life = true,
  ): Command => [
    'Adjust_commander_damage',
    { target_seat, source_seat, commander_name, delta, also_adjust_life },
  ],
  adjustCommanderCasts: (seat: Seat, commander_name: string, delta: number): Command => [
    'Adjust_commander_casts',
    { seat, commander_name, delta },
  ],
  createToken: (card: CardRef, count = 1, position: Position | null = null): Command => [
    'Create_token',
    { card, count, position },
  ],
  copyObject: (object_id: number, position: Position | null = null): Command => [
    'Copy_object',
    { object_id, position },
  ],
  removeToken: (object_id: number): Command => ['Remove_token', { object_id }],
  attach: (object_id: number, target_object_id: number): Command => [
    'Attach',
    { object_id, target_object_id },
  ],
  detach: (object_id: number): Command => ['Detach', { object_id }],
  setFaceDown: (object_id: number, face_down: boolean): Command => [
    'Set_face_down',
    { object_id, face_down },
  ],
  transform: (object_id: number): Command => ['Transform', { object_id }],
  flip: (object_id: number): Command => ['Flip', { object_id }],
  changeController: (object_id: number, new_controller: Seat): Command => [
    'Change_controller',
    { object_id, new_controller },
  ],
  setNote: (object_id: number, note: string): Command => ['Set_note', { object_id, note }],
  cast: (object_id: number, targets: Target[] = []): Command => ['Cast', { object_id, targets }],
  addStackPlaceholder: (
    label: string,
    source_object_id: number | null = null,
    targets: Target[] = [],
  ): Command => ['Add_stack_placeholder', { label, source_object_id, targets }],
  addTargetArrow: (source: ArrowSource, target: Target): Command => [
    'Add_target_arrow',
    { source, target },
  ],
  removeTargetArrow: (source: ArrowSource, target: Target): Command => [
    'Remove_target_arrow',
    { source, target },
  ],
  clearArrows: (): Command => ['Clear_arrows'],
  passPriority: (): Command => ['Pass_priority'],
  reopenPriority: (): Command => ['Reopen_priority'],
  setAutoPass: (mode: AutoPassMode): Command => ['Set_auto_pass', { mode }],
  resolveTopOfStack: (): Command => ['Resolve_top_of_stack'],
  counterStackItem: (stack_item_id: number): Command => ['Counter_stack_item', { stack_item_id }],
  nextStep: (): Command => ['Next_step'],
  setStep: (step: Step): Command => ['Set_step', { step }],
  endTurn: (): Command => ['End_turn'],
  mulligan: (free = false): Command => ['Mulligan', { free }],
  rollDie: (sides: number): Command => ['Roll_die', { sides }],
  flipCoin: (): Command => ['Flip_coin'],
  chat: (message: string): Command => ['Chat', { message }],
  undo: (): Command => ['Undo'],
};
